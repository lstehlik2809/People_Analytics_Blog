"""Reproducible, data-bound figures for the personality-pairing reanalysis.

Run after baseline.py, bayesian.py (primary and diffuse), and methods_check.py.
Only reads aggregate estimates; never refits models or changes source data.
"""
from pathlib import Path
import hashlib
import json
import numpy as np
import pandas as pd
import matplotlib
matplotlib.use('Agg')
import matplotlib.pyplot as plt
from matplotlib.lines import Line2D
from matplotlib.ticker import MultipleLocator, FuncFormatter

ROOT = Path(__file__).resolve().parent
RESULTS = ROOT / 'results'
OUT = ROOT / 'figures'
OUT.mkdir(exist_ok=True)
TRAITS = ['openness', 'conscientiousness', 'extraversion', 'agreeableness', 'neuroticism']
PAIRS = [('extraversion', 'conscientiousness'),
         ('conscientiousness', 'agreeableness'),
         ('neuroticism', 'conscientiousness')]
COLORS = {'original': '#737E87', 'diffuse': '#315EA8', 'primary': '#087F80',
          'equal_creator': '#B76525', 'ink': '#20303D', 'muted': '#53616D',
          'grid': '#E7EBEE', 'background': '#FFFFFF'}
MARKERS = {'original': 'o', 'diffuse': 's', 'primary': 'D', 'equal_creator': 'D'}
MODEL_LABELS = {'original': 'Original specification', 'diffuse': 'Crossed model',
                'primary': 'Crossed + shared shrinkage'}
SOURCE = 'Ju & Aral (2026), OSF qr5ae  |  Exploratory reanalysis, 10 Dec 2026'
plt.rcParams.update({'font.family': ['Inter', 'DejaVu Sans'], 'font.size': 13,
    'text.color': COLORS['ink'], 'axes.labelcolor': COLORS['ink'],
    'xtick.color': COLORS['muted'], 'ytick.color': COLORS['ink'],
    'axes.spines.top': False, 'axes.spines.right': False,
    'axes.spines.left': False, 'axes.spines.bottom': False,
    'svg.fonttype': 'path', 'figure.facecolor': COLORS['background'],
    'axes.facecolor': COLORS['background'], 'savefig.facecolor': COLORS['background']})


def load_estimates():
    tables = {}
    for model, filename in [('original', 'original_ordinal.csv'),
                            ('diffuse', 'diffuse_interactions.csv'),
                            ('primary', 'primary_interactions.csv')]:
        path = RESULTS / filename
        if not path.exists():
            raise FileNotFoundError(f'Complete the specified fit first: {path}')
        table = pd.read_csv(path)
        assert len(table) == 25 and not table.duplicated(['human', 'ai']).any()
        table['estimate'] = table['beta'] if model == 'original' else table['median']
        assert np.isfinite(table[['estimate', 'lower', 'upper']]).all().all()
        assert (table.lower <= table.estimate).all() and (table.estimate <= table.upper).all()
        table['model'] = model
        tables[model] = table
    return tables


def pair_row(table, human, ai):
    selected = table[(table.human == human) & (table.ai == ai)]
    assert len(selected) == 1
    return selected.iloc[0]


def tidy_axis(ax, lim, step=.05):
    ax.set_xlim(lim)
    ax.set_axisbelow(True)
    ax.xaxis.set_major_locator(MultipleLocator(step))
    ax.xaxis.set_major_formatter(FuncFormatter(lambda x, _: '0' if abs(x) < 1e-10 else f'{x:+.2f}'.replace('-', '\u2212')))
    ax.grid(axis='x', color=COLORS['grid'], linewidth=.8)
    ax.axvline(0, color='#89959E', linewidth=1.2, zorder=1)
    ax.tick_params(axis='both', length=0, pad=9)


def bounds(rows, step=.05):
    lo = min(0, min(float(r['lower']) for r in rows))
    hi = max(0, max(float(r['upper']) for r in rows))
    return (np.floor((lo-.015)/step)*step, np.ceil((hi+.015)/step)*step)


def interval(ax, row, y, model, markersize=8, linewidth=2.2):
    ax.plot([row['lower'], row['upper']], [y, y], color=COLORS[model],
            linewidth=linewidth, solid_capstyle='round', zorder=3)
    ax.plot(row['estimate'], y, marker=MARKERS[model], color=COLORS[model],
            markersize=markersize, markeredgecolor='white', markeredgewidth=.8, zorder=4)


def legend(fig, models, labels=None, y=.80, fontsize=12.5):
    labels = labels or MODEL_LABELS
    handles = [Line2D([0], [0], color=COLORS[m], marker=MARKERS[m], lw=2,
              markersize=7, label=labels[m]) for m in models]
    fig.legend(handles=handles, loc='upper left', bbox_to_anchor=(.06, y),
               ncol=len(models), frameon=False, fontsize=fontsize,
               handlelength=1.6, columnspacing=1.9, handletextpad=.6)


def export(fig, name, dpi=160):
    fig.savefig(OUT / f'{name}.png', dpi=dpi)
    fig.savefig(OUT / f'{name}.svg')
    plt.close(fig)


def headline_figure(tables, preview=False):
    models = ['original', 'diffuse', 'primary']
    rows = [pair_row(tables[m], h, a) for h, a in PAIRS for m in models]
    fig = plt.figure(figsize=(12, 6.3) if preview else (12.8, 8.0))
    fig.text(.06, .95, 'OPEN DATA, ANOTHER LOOK', size=11, weight='bold', color=COLORS['primary'])
    fig.text(.06, .885, 'The headline pairings weaken under reanalysis',
             size=25 if preview else 26, weight='bold')
    fig.text(.06, .835, 'Three highlighted interactions; every estimate is shown with its uncertainty.',
             size=12.5, color=COLORS['muted'])
    legend(fig, models, y=.796, fontsize=12 if preview else 13)
    ax = fig.add_axes([.345, .255 if preview else .285, .60, .435 if preview else .41])
    tidy_axis(ax, bounds(rows))
    ys = np.array([2., 1., 0.])
    for i, (h, a) in enumerate(PAIRS):
        if i % 2 == 0:
            ax.axhspan(ys[i]-.43, ys[i]+.43, color='#F5F7F8', zorder=0)
        for m, dy in zip(models, [.23, 0, -.23]):
            interval(ax, pair_row(tables[m], h, a), ys[i]+dy, m, markersize=7.5 if preview else 8.5)
    ax.set_ylim(-.5, 2.5)
    ax.set_yticks(ys, [f'{h.capitalize()} (human)\n\u00d7 {a} (AI)' for h, a in PAIRS])
    ax.tick_params(axis='y', labelsize=13 if preview else 14, pad=15)
    ax.tick_params(axis='x', labelsize=11 if preview else 12)
    ax.set_xlabel('Interaction estimate (standardized log-odds)', fontsize=12.5, labelpad=12)
    if preview:
        fig.text(.06, .137, 'One human-trait SD changes the high-minus-low AI-prompt contrast. Zero = no interaction.', size=10.4)
        fig.text(.06, .093, 'Bars: original 95% confidence intervals; Bayesian 95% credible intervals.', size=10.4, color=COLORS['muted'])
        fig.text(.06, .052, 'Marginal and conditional models differ; movement is not due to clustering alone.', size=10.4, color=COLORS['muted'])
        fig.text(.06, .016, SOURCE, size=9.4, color=COLORS['muted'])
    else:
        fig.text(.06, .173, 'One SD higher human trait changes the high-minus-low AI-prompt contrast by this amount.', size=12)
        fig.text(.06, .135, 'Zero means no modeled interaction. A negative interaction is not itself a harmful-pairing effect.', size=12)
        fig.text(.06, .096, 'Bars: 95% confidence intervals (original) or 95% credible intervals (Bayesian models).', size=11, color=COLORS['muted'])
        fig.text(.06, .062, 'Original and hierarchical coefficients are marginal and conditional; their movement is not a pure clustering effect.', size=10.7, color=COLORS['muted'])
        fig.text(.06, .023, SOURCE, size=10, color=COLORS['muted'])
    export(fig, 'preview' if preview else 'headline_interactions', dpi=100 if preview else 160)


def weighting_figure():
    table = pd.read_csv(ROOT / 'methods_check_interactions.csv')
    models = ['original', 'diffuse', 'equal_creator']
    sources = {'original': 'rating_ols_naive',
               'diffuse': 'rating_ols_creator_rater_cluster',
               'equal_creator': 'creator_equal_wls_creator_rater_cluster'}
    labels = {'original': 'Naive uncertainty', 'diffuse': 'Creator + rater clustering',
              'equal_creator': 'Clustering + equal creator weight'}
    selected = []
    for h, a in PAIRS:
        term = f'{h}_human_x_{a}_model'
        for m in models:
            row = table[(table.model == sources[m]) & (table.term == term)].copy()
            assert len(row) == 1
            row['series'] = m
            selected.append(row)
    data = pd.concat(selected, ignore_index=True)
    for h, a in PAIRS:
        t = f'{h}_human_x_{a}_model'
        v = data[data.term == t].set_index('series')
        np.testing.assert_allclose(v.loc['original', 'estimate'], v.loc['diffuse', 'estimate'], rtol=0, atol=1e-12)
    fig = plt.figure(figsize=(12.8, 8.0))
    fig.text(.06, .95, 'A CHECK ON THE ORIGINAL 1\u20137 SCORE SCALE', size=11, weight='bold', color=COLORS['diffuse'])
    fig.text(.06, .884, 'Accounting for shared ratings widens the intervals', size=25, weight='bold')
    fig.text(.06, .832, 'The gray and blue points are identical; allowing shared creators and raters widens their intervals.', size=12, color=COLORS['muted'])
    legend(fig, models, labels, y=.792, fontsize=11.6)
    ax = fig.add_axes([.345, .28, .60, .41])
    tidy_axis(ax, bounds(data.to_dict('records')))
    for i, (h, a) in enumerate(PAIRS):
        y = 2-i
        if i % 2 == 0:
            ax.axhspan(y-.43, y+.43, color='#F5F7F8', zorder=0)
        term = f'{h}_human_x_{a}_model'
        for m, dy in zip(models, [.23, 0, -.23]):
            row = data[(data.term == term) & (data.series == m)].iloc[0]
            interval(ax, row, y+dy, m, markersize=8.5)
    ax.set_ylim(-.5, 2.5)
    ax.set_yticks([2, 1, 0], [f'{h.capitalize()} (human)\n\u00d7 {a} (AI)' for h, a in PAIRS])
    ax.tick_params(axis='y', labelsize=14, pad=15)
    ax.set_xlabel('Interaction estimate (rating points per human-trait SD)', fontsize=12.5, labelpad=12)
    fig.text(.06, .173, 'Each point is a change in the high-minus-low AI-prompt contrast, not the overall effect of a pairing.', size=11.8)
    fig.text(.06, .131, 'All bars are pointwise 95% confidence intervals from the unrounded rating-composite OLS checks.', size=11.3, color=COLORS['muted'])
    fig.text(.06, .091, 'Orange additionally gives each creator equal total weight; this changes whose average the model describes.', size=11.3, color=COLORS['muted'])
    fig.text(.06, .051, 'Clustering accounts for shared creators and raters. These intervals are not adjusted for 25 comparisons.', size=11, color=COLORS['muted'])
    fig.text(.06, .016, SOURCE, size=10, color=COLORS['muted'])
    data.to_csv(OUT / 'weighting_plot_data.csv', index=False)
    export(fig, 'dependence_and_weighting')


def all_interactions(tables):
    fig = plt.figure(figsize=(12.8, 11.6))
    fig.text(.06, .956, 'THE FULL SET OF COMPARISONS', size=11, weight='bold', color=COLORS['primary'])
    fig.text(.06, .912, 'All 25 interactions, with and without shared shrinkage', size=23, weight='bold')
    fig.text(.06, .876, 'Each panel fixes one human trait; rows vary the randomized AI prompt. Bars are 95% credible intervals.', size=11.7, color=COLORS['muted'])
    legend(fig, ['diffuse', 'primary'], y=.85, fontsize=12.5)
    combined = pd.concat([tables['diffuse'], tables['primary']])
    lim = bounds(combined.to_dict('records'))
    gs = fig.add_gridspec(3, 2, left=.19, right=.95, top=.775, bottom=.14, wspace=.80, hspace=.47)
    for i, h in enumerate(TRAITS):
        ax = fig.add_subplot(gs[i//2, i%2])
        tidy_axis(ax, lim, step=.10)
        ax.set_title(f'Human {h}', loc='left', fontsize=15, fontweight='bold', pad=12)
        for j, a in enumerate(TRAITS):
            y = 4-j
            if j % 2 == 0:
                ax.axhspan(y-.43, y+.43, color='#F6F8F9', zorder=0)
            for m, dy in [('diffuse', .13), ('primary', -.13)]:
                interval(ax, pair_row(tables[m], h, a), y+dy, m, markersize=5.8, linewidth=1.9)
        ax.set_ylim(-.5, 4.5)
        ax.set_yticks(range(4, -1, -1), [a.capitalize() for a in TRAITS])
        ax.tick_params(axis='y', labelsize=11.5, pad=8)
        ax.tick_params(axis='x', labelsize=10.5, pad=5)
    ax = fig.add_subplot(gs[2, 1]); ax.axis('off')
    ax.text(0, .92, 'How to read this', size=15, fontweight='bold', transform=ax.transAxes)
    ax.text(0, .72, 'Zero = no modeled interaction.\n\nBlue: independent interaction priors.\nTeal: a shared shrinkage prior.\n\nBoth models account for repeated\ncreators, advertisements, and raters.',
            size=12, linespacing=1.4, va='top', transform=ax.transAxes, color=COLORS['muted'])
    fig.text(.06, .085, 'Horizontal scale: change in high-minus-low AI-prompt log-odds contrast per one human-trait SD.', size=11.7)
    fig.text(.06, .051, 'Both models are conditional cumulative-logit models. Intervals describe model-based uncertainty, not a personalization guarantee.', size=10.8, color=COLORS['muted'])
    fig.text(.06, .019, SOURCE, size=10, color=COLORS['muted'])
    export(fig, 'all_interactions')


def main():
    tables = load_estimates()
    pd.concat(tables.values()).to_csv(OUT / 'ordinal_plot_data.csv', index=False)
    headline_figure(tables)
    headline_figure(tables, preview=True)
    weighting_figure()
    all_interactions(tables)
    primary = tables['primary']
    diffuse = tables['diffuse']
    diagnostics = {m: json.loads((RESULTS / f'{m}_diagnostics.json').read_text())
                   for m in ['primary', 'diffuse']}
    gates = {m: {
        'draws_per_chain': d['draws_per_chain'],
        'max_global_rhat': d['global_parameters']['max_rhat'],
        'min_global_bulk_ess': d['global_parameters']['min_ess_bulk'],
        'divergences': d['divergences'],
        'ready': d['global_parameters']['max_rhat'] < 1.01
                 and d['global_parameters']['min_ess_bulk'] >= 400
                 and d['divergences'] == 0
    } for m, d in diagnostics.items()}
    input_files = ['results/original_ordinal.csv', 'results/primary_interactions.csv',
                   'results/diffuse_interactions.csv', 'methods_check_interactions.csv']
    meta = {
      'status': 'ready for final review' if all(g['ready'] for g in gates.values()) else 'preliminary; sampling diagnostic gate pending',
      'source_diagnostics': gates,
      'design': 'Aligned dots and intervals preserve signed estimates and uncertainty; small multiples retain all 25 interactions. A heatmap was rejected because color alone would obscure interval width.',
      'input_files': input_files,
      'source_sha256': {p: hashlib.sha256((ROOT / p).read_bytes()).hexdigest() for p in input_files},
      'preview_pixels': [1200, 630],
      'headline_interactions_alt': 'Three paper-highlighted human-trait by AI-prompt interactions, comparing original ordinal estimates with two crossed Bayesian models. The reanalysis estimates are closer to zero; uncertainty is shown, and shared shrinkage pulls estimates toward zero. Original confidence intervals and Bayesian credible intervals answer different questions.',
      'dependence_and_weighting_alt': 'Three highlighted interactions on the original rating-point scale. Creator-and-rater clustering widens the naive intervals without changing point estimates. Equal creator weighting also shifts the estimates toward zero. Intervals are pointwise and not multiplicity adjusted.',
      'all_interactions_alt': 'Five panels show all 25 human-trait by AI-prompt interactions on one scale. In the crossed model with independent priors, human conscientiousness by AI openness has a positive 95 percent interval excluding zero; the other 24 intervals include zero. All 25 intervals include zero under shared shrinkage.',
      'primary_intervals_excluding_zero': int(((primary.lower > 0) | (primary.upper < 0)).sum()),
      'diffuse_intervals_excluding_zero': int(((diffuse.lower > 0) | (diffuse.upper < 0)).sum()),
      'limitations': 'Exploratory reanalysis. Original and hierarchical ordinal coefficients are marginal and conditional, so changes cannot all be attributed to dependence correction. Negative interaction coefficients are not themselves negative total pairing effects. OLS weighting changes the estimand.'
    }
    (OUT / 'chart_metadata.json').write_text(json.dumps(meta, indent=2))
    print(json.dumps(meta, indent=2))


if __name__ == '__main__':
    main()
