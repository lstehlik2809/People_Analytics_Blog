"""People Analytics chart helpers. Importing this module leaves global styles alone."""
from pathlib import Path

PA = {
    "ink": "#182F3B", "petrol": "#155D73", "slate": "#587187",
    "green": "#006D59", "rust": "#AD491C", "purple": "#69479B",
    "text": "#354C5B", "muted": "#435969", "subtitle": "#395160",
    "grid": "#DFE6EA", "band": "#C8E1EB", "mid": "#81B3C5", "context": "#94B9C9",
    "pale": "#EBF3F6", "paper": "#FFFFFF",
}


def pa_colours(**roles):
    """Example: pa_colours(Current="petrol", Previous="slate")."""
    return {name: PA[key] for name, key in roles.items()}


def _grid(grid):
    if grid not in ("x", "y", "both", "none"):
        raise ValueError("grid must be x, y, both or none")
    return grid


def style_ax(ax, grid="y", base_size=13):
    """Style an existing Matplotlib axis without changing scales or data."""
    _grid(grid)
    ax.set_facecolor(PA["paper"])
    ax.set_axisbelow(True)
    for spine in ax.spines.values():
        spine.set_visible(False)
    ax.tick_params(axis="both", which="both", length=0, pad=5,
                   labelsize=base_size-2, colors=PA["text"])
    ax.grid(False, which="both")
    if grid != "none":
        ax.grid(True, axis=grid, color=PA["grid"], linewidth=0.75)
    for axis in (ax.xaxis, ax.yaxis):
        axis.label.set(size=base_size-1, color=PA["ink"])
        axis.labelpad = 7
    ax.title.set(size=base_size, weight="bold", color=PA["ink"])
    return ax


def pa_figure(title, subtitle="", caption="", *, grid="y", width=6.9,
              height=4.6, base_size=13, dpi=192):
    """Return a Matplotlib figure and axis. Use explicit newlines in long labels."""
    import matplotlib.pyplot as plt
    _grid(grid)
    size = base_size
    top = 10
    labels = []
    for value, pts, weight, color in [
        (title, size+3, "bold", "ink"), (subtitle, size-2, "normal", "subtitle")
    ]:
        if value:
            labels.append((value, top, pts, weight, PA[color]))
            top += (value.count("\n")+1) * pts * 1.26 + 5
    bottom = 8 + ((caption.count("\n")+1) * (size-3) * 1.3 + 5 if caption else 0)
    if top + bottom + 72 >= height * 72:
        raise ValueError("Increase height to leave space for the plot.")
    fig, ax = plt.subplots(figsize=(width, height), dpi=dpi,
                           facecolor=PA["paper"], layout="constrained")
    fig.get_layout_engine().set(rect=(0.012, bottom/(height*72), 0.968,
                                      1-(top+bottom)/(height*72)))
    for value, offset, pts, weight, color in labels:
        fig.text(0.02, 1-offset/(height*72), value, ha="left", va="top",
                 fontsize=pts, weight=weight, color=color)
    if caption:
        fig.text(0.02, 8/(height*72), caption, ha="left", va="bottom",
                 fontsize=size-3, color=PA["muted"])
    return fig, style_ax(ax, grid, base_size)


def theme_pa(grid="y", width=6.9, height=4.6, base_size=13, dpi=192):
    """Optional plotnine theme. Add after the plot layers and labels."""
    from plotnine import theme_minimal, theme, element_text, element_line, element_blank, element_rect
    _grid(grid)
    line = element_line(color=PA["grid"], size=0.75)
    return theme_minimal(base_size=base_size) + theme(
        figure_size=(width, height), dpi=dpi,
        plot_background=element_rect(fill=PA['paper'], color=PA['paper']),
        panel_background=element_rect(fill=PA['paper'], color=PA['paper']),
        plot_title=element_text(size=base_size+3, weight="bold", color=PA["ink"], ha="left"),
        plot_subtitle=element_text(size=base_size-2, color=PA["subtitle"], ha="left"),
        plot_caption=element_text(size=base_size-3, color=PA["muted"], ha="left"),
        axis_text=element_text(size=base_size-2, color=PA["text"]),
        axis_title=element_text(size=base_size-1, color=PA["ink"]),
        strip_text=element_text(size=base_size-1, weight="bold", color=PA["ink"]),
        panel_grid_minor=element_blank(),
        panel_grid_major_x=line if grid in ("x", "both") else element_blank(),
        panel_grid_major_y=line if grid in ("y", "both") else element_blank(),
        legend_position="top",
    )


def save_pa(fig, path="chart.png", dpi=192):
    """Export a Matplotlib figure or a plotnine ggplot at its configured size."""
    if Path(path).suffix.lower() not in (".png", ".pdf", ".svg"):
        raise ValueError("Use .png, .pdf or .svg.")
    if hasattr(fig, "savefig"):
        fig.savefig(path, dpi=dpi, facecolor=PA["paper"], bbox_inches=None)
    else:
        fig.save(filename=str(path), dpi=dpi, verbose=False, facecolor=PA['paper'])
