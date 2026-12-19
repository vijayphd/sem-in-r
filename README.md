<div align="center">

# SEM in R for Management Research

**A complete, reviewer-ready structural equation modelling workflow in free R packages: EFA → CFA → reliability and validity → invariance → SEM → mediation → moderation.**

[![R](https://img.shields.io/badge/R-4.x-276DC3.svg?logo=r)](https://www.r-project.org/)
[![lavaan](https://img.shields.io/badge/lavaan-0.6%2B-2b4c7e.svg)](https://lavaan.ugent.be/)
[![Quarto](https://img.shields.io/badge/Quarto-report-75AADB.svg)](https://quarto.org/)
[![License: MIT](https://img.shields.io/badge/license-MIT-blue.svg)](LICENSE)
[![Launch in Binder](https://mybinder.org/badge_logo.svg)](https://mybinder.org/v2/gh/vijayphd/sem-in-r/HEAD?urlpath=rstudio)

**[Read the full worked analysis →](analysis.md)**

<img src="figures/path-diagram.png" alt="Standardised structural model: performance pressure and supervisor support predict work engagement, creative work involvement and unethical pro-organizational behaviour" width="720">

</div>

Most SEM tutorials stop at "the model fits". A thesis committee or journal reviewer wants more: why this many factors, which items were dropped and why, CR and AVE, HTMT, common method bias, invariance before group comparisons, and bootstrapped indirect effects. This repository does every one of those steps on one dataset. It explains each cut-off with its citation and ends with a results paragraph you can adapt, with every number filled in by code.

The free alternative to AMOS, Mplus or SmartPLS for a typical survey-based management study.

## What's covered

| Step | What you get | Judged against |
|---|---|---|
| 1. Data screening | Reverse coding, missing data, skewness and kurtosis | ±2 / ±7 (Kline, 2016) |
| 2. EFA | KMO, Bartlett, parallel analysis, oblimin loadings | KMO > .80, loadings > .50 |
| 3. CFA | Robust fit indices, item deletion, modification indices | CFI/TLI ≥ .95, RMSEA ≤ .06, SRMR ≤ .08 |
| 4. Reliability and validity | α, CR, AVE, Fornell–Larcker, HTMT | CR ≥ .70, AVE ≥ .50, HTMT < .85 |
| 5. Common method bias | Harman's single-factor test | < 50% variance |
| 6. Measurement invariance | Configural → metric → scalar across gender | ΔCFI ≤ .01, ΔRMSEA ≤ .015 |
| 7. Structural model | Hypothesis table, bootstrapped indirect and total effects, path diagram | 95% CI excludes 0 |
| 8. Moderation | Mean-centred interaction, simple slopes, interaction plot | Significant product term |
| 9. Write-up | An APA-style results paragraph with inline values | — |

## Quick start

```r
install.packages(c("lavaan", "semTools", "psych", "GPArotation", "semPlot", "knitr"))
```

```bash
git clone https://github.com/vijayphd/sem-in-r.git
cd sem-in-r
quarto render analysis.qmd
```

This writes `analysis.html` and `analysis.md`.

No Quarto? Open `analysis.qmd` in RStudio and click **Render**, or run the chunks one by one. To pull out a plain R script, use `knitr::purl("analysis.qmd")`.

## Use it on your own data

1. Put your survey CSV in `data/`, one column per item.
2. Change the `model_cfa` syntax to your constructs and items.
3. Change the structural paths and the labelled indirect effects in `model_sem`.
4. Re-render. The tables, cut-off checks and the write-up paragraph update themselves.

The reporting functions live in [`R/sem_helpers.R`](R/sem_helpers.R) and work with any lavaan CFA:

```r
source("R/sem_helpers.R")
fit_table(fit)               # fit indices with cut-offs
loading_table(fit)           # standardised loadings, weak items flagged
reliability_table(fit, data) # alpha, CR, AVE
fornell_larcker(fit)         # sqrt(AVE) vs latent correlations
htmt_table(fit, data)        # heterotrait-monotrait ratios
invariance_table(list(Configural = f1, Metric = f2, Scalar = f3))
```

## The example study

[`data/workplace_survey.csv`](data/workplace_survey.md) has 600 synthetic employees and 22 five-point Likert items on five constructs: Performance Pressure, Perceived Supervisor Support, Work Engagement, Creative Work Involvement and Unethical Pro-organizational Behaviour. The data was generated from a known model with three deliberate traps: one reverse-coded item, one weak item and one cross-loading. You can check that each step finds what was planted. The items were written for this dataset and are not a validated scale.

It comes from [teaching-datasets](https://github.com/vijayphd/teaching-datasets), which has more synthetic data for classroom use.

## Notes and choices

- **Estimator.** MLR (robust ML) for the measurement model. For strongly skewed or 3-point items, switch to `estimator = "WLSMV", ordered = TRUE`.
- **Bootstrap.** 1,000 resamples keep the render fast. Use 5,000 or more for a paper.
- **Moderation.** Composite scores are used because most journals in the field report it that way. For a latent interaction, see `semTools::indProd()` or `modsem`.
- **Harman's test** is weak evidence. If a reviewer pushes, add a common latent method factor or a marker variable.
- **PLS-SEM** (seminr, SmartPLS-style) on the same data is in the companion repository [pls-sem-in-r](https://github.com/vijayphd/pls-sem-in-r).

## Cite

> Vijayakumar, P. (2026). *SEM in R for management research: a reviewer-ready workflow*. GitHub. https://github.com/vijayphd/sem-in-r

Please also cite the packages: lavaan (Rosseel, 2012), semTools and psych.

---

<sub>Made by [Dr. Vijayakumar P](https://vijayphd.com) · Ph.D. (Management), MBA, UGC JRF · free open textbooks at [yuvijen.com](https://yuvijen.com) · [YouTube](https://www.youtube.com/@profvijayphd) · [LinkedIn](https://www.linkedin.com/in/vijaymbaphd)</sub>
