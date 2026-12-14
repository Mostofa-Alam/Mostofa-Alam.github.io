# Mostofa Monzurul Alam: portfolio site

Personal portfolio of Mostofa Monzurul Alam, built with [Quarto](https://quarto.org) and R and published with GitHub Pages.

## Featured project: *The AI Divide*

A data story about U.S. business AI adoption, built from Census Business Trends and Outlook Survey (BTOS) data, November 2025 – October 2026, with a state-level analysis of broadband, education and new-business formation.

- Story: `projects/ai-divide/index.qmd`
- Methods and code: `projects/ai-divide/methods.qmd`
- R scripts: `R/00_theme.R` (chart theme), `R/01_get_external_data.R` (CBP + BFS download), `R/02_prepare_data.R` (cleaning, joins, models)
- Raw data: `data/btos`, `data/acs`, `data/external` · Cleaned outputs: `data/clean`

## Rebuild the site

```r
# in R, from the project root (packages: tidyverse, readxl, lubridate, scales, ggrepel, statebins, knitr, broom, ragg)
quarto::quarto_render()
```

or from a terminal: `quarto render`. The site is written to `docs/`, which GitHub Pages serves (Settings → Pages → Branch: `main`, folder `/docs`).

Charts use the Avenir Next font (macOS). On other systems, change `chart_font` in `R/00_theme.R`.
