# Grafy pro blog

Otevři projekt `People_Analytics_Blog.Rproj` v RStudiu a vyber si graf v [galerii](galerie.html). Volba **První graf** zkopíruje i úvodní blok pro daný jazyk. Pro další grafy ve stejném jazyce použij **Další graf**. Volba **Jen kód** se hodí do rozepsaného bloku. Uprav data, nadpisy, popisky, meze os, alternativní text a název bloku.

## Načtení stylu v článku

Příkazy pro vybraný jazyk vlož jednou do úvodního bloku R s `include=FALSE`. Pro článek s oběma jazyky použij obě dvojice. Balíček `here` najde kořen projektu i při spuštění **Knit** ze složky v `_posts`.

**R a ggplot2** · [Vzor článku](starter-r.Rmd)

```r
library(ggplot2)
source(here::here("scripts/charts/pa_charts.R"), local = TRUE)
```

Ke grafu přidej `+ theme_pa()`. Hlavní řadě nastav `colour = pa$petrol`. Pro pojmenované skupiny použij například `scale_colour_manual(values = pa_colours(Current = "petrol", Previous = "slate"))`.

**Python přes reticulate** · [Vzor článku](starter-python.Rmd)

```r
library(reticulate)
invisible(import_from_path("pa_charts", here::here("scripts/charts")))
```

V blocích Pythonu potom stačí běžný import.

```python
from pa_charts import PA, pa_figure, style_ax, theme_pa, save_pa
```

Pro Matplotlib vytvoř graf pomocí `fig, ax = pa_figure("Nadpis", "Podnadpis", "Zdroj")` nebo uprav existující osu přes `style_ax(ax)`. Hlavní řadě nastav `color=PA["petrol"]`. Pro plotnine přidej `+ theme_pa()`.

Pokud chceš v článku použít plotnine a je nainstalovaný v Pythonu dostupném přes PATH, vlož v nové relaci R hned za `library(reticulate)` řádek `use_python(Sys.which("python"), required = TRUE)`. Udělej to před prvním importem i v článku, který začíná Matplotlibem. Ukázka **První graf** pro plotnine tento výběr obsahuje. Pokud používáš vlastní prostředí s plotnine, vyber jeho Python nebo tento řádek vynech, když je už vybraný.

## Práce se stylem

- Sdílené funkce a barvy najdeš v [pa_charts.R](pa_charts.R) a [pa_charts.py](pa_charts.py). Změny se projeví při novém vykreslení článků, které tyto soubory načítají. Po změně modulu Pythonu restartuj běžící relaci R. Při zapnuté cache obnov také dotčené bloky.
- Pro vodorovné sloupce nastav mřížku na `"x"`, pro časovou řadu na `"y"`, pro obě osy na `"both"`, pro odstranění mřížky na `"none"`. Petrolejová zvýrazňuje hlavní řadu, modrošedá srovnání. Zelenou ponech pro pozitivní význam.
- Příklady v galerii používají smyšlená data. Procenta mají rozsah 0 až 100 a meze intervalů pocházejí ze vstupních dat. Vlastní obrázek můžeš uložit pomocí `save_pa(p, "graf.png")` v R nebo `save_pa(fig, "graf.png")` v Pythonu.
- Pro vzory `.Rmd` potřebuješ Distill, knitr, rmarkdown a here. Grafy v R používají ggplot2 a ragg. Python používá reticulate a Matplotlib, volitelně plotnine a pandas.
- Vzorové články mají `draft: true`. Zachovej vlastní hlavičku článku. Složka `scripts` je v `_site.yml` vynechaná z publikace, galerie slouží pro místní práci.
