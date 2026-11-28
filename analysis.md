# From survey to structural model: a complete SEM workflow in R
Dr. Vijayakumar P
2026-11-28

This walk-through takes one survey dataset through every step a
management thesis or journal article needs, using only free R packages.
Each step reports what reviewers ask for and the cut-off it is judged
against.

The data is [`data/workplace_survey.csv`](data/workplace_survey.md): 600
synthetic employees answering 22 five-point Likert items on five
constructs. Because it is synthetic, the true model is known, so you can
check whether each step recovers it.

| Construct | Items | Role |
|----|----|----|
| Performance Pressure (PP) | PP1–PP5 | Predictor (PP5 reverse-coded) |
| Perceived Supervisor Support (PSS) | PSS1–PSS4 | Predictor and moderator (PSS4 is weak) |
| Work Engagement (WE) | WE1–WE4 | Mediator |
| Creative Work Involvement (CWI) | CWI1–CWI4 | Outcome |
| Unethical Pro-organizational Behaviour (UPB) | UPB1–UPB5 | Outcome |

``` r
library(lavaan)
library(semTools)
library(psych)
library(knitr)
source("R/sem_helpers.R")

survey <- read.csv("data/workplace_survey.csv")
items <- grep("^(PP|PSS|WE|CWI|UPB)[0-9]$", names(survey), value = TRUE)
```

## 1. Data screening

Reverse-code PP5 first. On a 1–5 scale, the recoded value is `6 - x`.

``` r
survey$PP5 <- 6 - survey$PP5

c(respondents = nrow(survey), missing_cells = sum(is.na(survey[items])))
```

      respondents missing_cells 
              600             0 

``` r
d <- describe(survey[items])[, c("mean", "sd", "skew", "kurtosis")]
kable(round(d, 2))
```

|      | mean |   sd |  skew | kurtosis |
|:-----|-----:|-----:|------:|---------:|
| PP1  | 3.13 | 1.01 |  0.04 |    -0.45 |
| PP2  | 3.14 | 1.03 | -0.07 |    -0.52 |
| PP3  | 3.05 | 1.07 | -0.12 |    -0.54 |
| PP4  | 2.84 | 1.03 |  0.14 |    -0.54 |
| PP5  | 2.72 | 1.00 |  0.03 |    -0.45 |
| PSS1 | 3.01 | 1.03 |  0.08 |    -0.48 |
| PSS2 | 3.02 | 1.03 | -0.03 |    -0.53 |
| PSS3 | 2.90 | 1.02 | -0.07 |    -0.43 |
| PSS4 | 3.14 | 1.00 | -0.04 |    -0.47 |
| WE1  | 2.96 | 1.02 |  0.03 |    -0.53 |
| WE2  | 2.91 | 1.03 |  0.05 |    -0.57 |
| WE3  | 3.05 | 1.09 | -0.04 |    -0.69 |
| WE4  | 2.88 | 1.01 |  0.04 |    -0.55 |
| CWI1 | 3.06 | 0.98 |  0.05 |    -0.45 |
| CWI2 | 3.27 | 0.95 | -0.06 |    -0.42 |
| CWI3 | 3.09 | 0.96 |  0.01 |    -0.39 |
| CWI4 | 3.02 | 0.98 |  0.07 |    -0.35 |
| UPB1 | 2.53 | 0.96 |  0.25 |    -0.26 |
| UPB2 | 2.53 | 1.00 |  0.29 |    -0.40 |
| UPB3 | 2.53 | 1.03 |  0.29 |    -0.58 |
| UPB4 | 2.49 | 0.99 |  0.31 |    -0.34 |
| UPB5 | 2.52 | 1.00 |  0.19 |    -0.65 |

All skewness values fall within ±2 and all kurtosis values within ±7
(Kline, 2016), so maximum-likelihood estimation with robust standard
errors (MLR) is reasonable. For strongly skewed ordinal items, use
`estimator = "WLSMV"` with `ordered = TRUE` instead.

## 2. Exploratory factor analysis

Check that the data can be factored, decide how many factors to keep,
then inspect the loadings.

``` r
kmo <- KMO(survey[items])
bart <- cortest.bartlett(cor(survey[items]), n = nrow(survey))
c(KMO = round(kmo$MSA, 3), Bartlett_chisq = round(bart$chisq), df = bart$df, p = signif(bart$p.value, 3))
```

               KMO Bartlett_chisq             df              p 
             0.895       6464.000        231.000          0.000 

KMO above .80 is “meritorious” (Kaiser, 1974), and a significant
Bartlett test means the correlation matrix is not an identity matrix.

``` r
pa <- fa.parallel(survey[items], fa = "fa", fm = "ml", plot = TRUE)
```

![Parallel analysis: keep factors whose eigenvalue beats the simulated
one.](analysis_files/figure-commonmark/parallel-1.png)

    Parallel analysis suggests that the number of factors =  5  and the number of components =  NA 

``` r
efa <- fa(survey[items], nfactors = pa$nfact, rotate = "oblimin", fm = "ml")
print(efa$loadings, cutoff = 0.30, sort = TRUE)
```

    Loadings:
         ML2    ML5    ML1    ML3    ML4   
    PP1   0.855                            
    PP2   0.731                            
    PP3   0.793                            
    PP4   0.727                            
    PP5   0.806                            
    UPB1         0.819                     
    UPB2         0.849                     
    UPB3         0.757                     
    UPB4         0.735                     
    UPB5         0.752                     
    WE1                 0.794              
    WE2                 0.738              
    WE3                 0.608              
    WE4                 0.873              
    CWI1                       0.781       
    CWI2                       0.723       
    CWI3                       0.692       
    CWI4                       0.761       
    PSS1                              0.790
    PSS2                              0.721
    PSS3                              0.722
    PSS4                                   

                     ML2   ML5   ML1   ML3   ML4
    SS loadings    3.092 3.079 2.342 2.269 1.739
    Proportion Var 0.141 0.140 0.106 0.103 0.079
    Cumulative Var 0.141 0.280 0.387 0.490 0.569

Parallel analysis suggests 5 factors, matching the five constructs.
Every item loads on its intended factor with no cross-loadings above
.30, except **PSS4**, whose loading falls well below the usual .50
threshold. It is a candidate for deletion, and the CFA confirms it.

## 3. Confirmatory factor analysis

``` r
model_cfa <- "
  PP  =~ PP1 + PP2 + PP3 + PP4 + PP5
  PSS =~ PSS1 + PSS2 + PSS3 + PSS4
  WE  =~ WE1 + WE2 + WE3 + WE4
  CWI =~ CWI1 + CWI2 + CWI3 + CWI4
  UPB =~ UPB1 + UPB2 + UPB3 + UPB4 + UPB5
"
fit0 <- cfa(model_cfa, data = survey, estimator = "MLR")
kable(subset(loading_table(fit0), Flag != ""))
```

|     | Construct | Item | Loading | p       | Flag          |
|:----|:----------|:-----|--------:|:--------|:--------------|
| 9   | PSS       | PSS4 |   0.224 | \< .001 | below cut-off |

Drop PSS4 and refit. Report the deletion and the reason in your paper.
Don’t drop items only to improve fit.

``` r
model_cfa <- sub("PSS3 \\+ PSS4", "PSS3", model_cfa)
fit_cfa <- cfa(model_cfa, data = survey, estimator = "MLR")
kable(fit_table(fit_cfa))
```

| Index      |   Value | Good fit                         |
|:-----------|--------:|:---------------------------------|
| Chi-square | 229.216 |                                  |
| df         | 179.000 |                                  |
| p          |   0.007 | \> .05 (rarely met with large n) |
| CFI        |   0.992 | \>= .95                          |
| TLI        |   0.991 | \>= .95                          |
| RMSEA      |   0.022 | \<= .06                          |
| SRMR       |   0.029 | \<= .08                          |

``` r
kable(loading_table(fit_cfa))
```

| Construct | Item | Loading | p       | Flag |
|:----------|:-----|--------:|:--------|:-----|
| PP        | PP1  |   0.844 | \< .001 |      |
| PP        | PP2  |   0.738 | \< .001 |      |
| PP        | PP3  |   0.781 | \< .001 |      |
| PP        | PP4  |   0.759 | \< .001 |      |
| PP        | PP5  |   0.811 | \< .001 |      |
| PSS       | PSS1 |   0.806 | \< .001 |      |
| PSS       | PSS2 |   0.731 | \< .001 |      |
| PSS       | PSS3 |   0.718 | \< .001 |      |
| WE        | WE1  |   0.803 | \< .001 |      |
| WE        | WE2  |   0.732 | \< .001 |      |
| WE        | WE3  |   0.781 | \< .001 |      |
| WE        | WE4  |   0.830 | \< .001 |      |
| CWI       | CWI1 |   0.780 | \< .001 |      |
| CWI       | CWI2 |   0.782 | \< .001 |      |
| CWI       | CWI3 |   0.740 | \< .001 |      |
| CWI       | CWI4 |   0.704 | \< .001 |      |
| UPB       | UPB1 |   0.815 | \< .001 |      |
| UPB       | UPB2 |   0.843 | \< .001 |      |
| UPB       | UPB3 |   0.800 | \< .001 |      |
| UPB       | UPB4 |   0.751 | \< .001 |      |
| UPB       | UPB5 |   0.726 | \< .001 |      |

Fit is good, but check the largest modification indices for anything the
model misses.

``` r
mi <- modindices(fit_cfa, sort. = TRUE, maximum.number = 5)
mi$Suggestion <- ifelse(mi$op == "=~", paste(mi$rhs, "also loads on", mi$lhs),
                        paste(mi$lhs, "and", mi$rhs, "residuals correlate"))
kable(mi[, c("Suggestion", "mi", "sepc.all")], digits = 2, row.names = FALSE,
      col.names = c("Suggestion", "MI", "Expected std. change"))
```

| Suggestion                        |    MI | Expected std. change |
|:----------------------------------|------:|---------------------:|
| WE3 also loads on CWI             | 41.66 |                 0.29 |
| WE1 and WE3 residuals correlate   | 10.65 |                -0.21 |
| CWI3 also loads on PSS            |  8.14 |                -0.10 |
| WE1 and WE4 residuals correlate   |  8.14 |                 0.21 |
| PSS2 and CWI3 residuals correlate |  7.71 |                -0.14 |

The top suggestion is a cross-loading of **WE3** (“time passes quickly
when I am working”) on CWI. That makes sense, since absorption in work
overlaps with creative involvement. Only add a path like this if theory
supports it, and say so in the paper. Here we keep the model as
specified, because fit already meets every cut-off.

## 4. Reliability and validity

**Convergent validity**: Cronbach’s α and composite reliability (CR) ≥
.70, and average variance extracted (AVE) ≥ .50 (Hair et al., 2019).

``` r
kable(reliability_table(fit_cfa, survey))
```

| Construct | Items | Alpha |    CR |   AVE | Meets cut-offs |
|:----------|------:|------:|------:|------:|:---------------|
| PP        |     5 | 0.890 | 0.891 | 0.619 | yes            |
| PSS       |     3 | 0.796 | 0.796 | 0.567 | yes            |
| WE        |     4 | 0.865 | 0.867 | 0.619 | yes            |
| CWI       |     4 | 0.839 | 0.838 | 0.565 | yes            |
| UPB       |     5 | 0.890 | 0.891 | 0.621 | yes            |

**Discriminant validity, Fornell–Larcker**: the diagonal (√AVE) should
exceed every correlation in its row and column.

``` r
kable(fornell_larcker(fit_cfa))
```

|     |     PP |    PSS |     WE |   CWI |   UPB |
|:----|-------:|-------:|-------:|------:|------:|
| PP  |  0.787 |     NA |     NA |    NA |    NA |
| PSS | -0.240 |  0.753 |     NA |    NA |    NA |
| WE  |  0.229 |  0.382 |  0.786 |    NA |    NA |
| CWI |  0.287 |  0.169 |  0.610 | 0.752 |    NA |
| UPB |  0.466 | -0.411 | -0.005 | 0.052 | 0.788 |

**Discriminant validity, HTMT**: every ratio should be below .85
(Henseler et al., 2015). HTMT is the stricter test and the one reviewers
now expect.

``` r
kable(htmt_table(fit_cfa, survey))
```

|     |    PP |   PSS |   WE |  CWI | UPB |
|:----|------:|------:|-----:|-----:|----:|
| PP  |    NA |    NA |   NA |   NA |  NA |
| PSS | 0.231 |    NA |   NA |   NA |  NA |
| WE  | 0.225 | 0.389 |   NA |   NA |  NA |
| CWI | 0.277 | 0.143 | 0.60 |   NA |  NA |
| UPB | 0.466 | 0.403 | 0.03 | 0.04 |  NA |

## 5. Common method bias

All constructs come from one self-report survey, so test whether a
single factor explains most of the variance (Harman’s test). It is a
weak test, but reviewers in management still ask for it. A stronger
check is to compare against a model that adds a common latent method
factor.

``` r
harman <- fa(survey[setdiff(items, "PSS4")], nfactors = 1, rotate = "none", fm = "ml")
single_share <- harman$Vaccounted["Proportion Var", 1]
round(single_share, 3)
```

    [1] 0.227

One factor explains 22.7% of the variance, below the 50% threshold
(Podsakoff et al., 2003).

## 6. Measurement invariance by gender

Before comparing men and women, show that the instrument measures the
same thing in both groups. Fit configural (same structure), metric
(equal loadings) and scalar (equal loadings and intercepts) models.
Invariance holds at each step if ΔCFI ≤ .01 and ΔRMSEA ≤ .015 (Chen,
2007).

``` r
configural <- cfa(model_cfa, data = survey, group = "gender", estimator = "MLR")
metric <- cfa(model_cfa, data = survey, group = "gender", estimator = "MLR", group.equal = "loadings")
scalar <- cfa(model_cfa, data = survey, group = "gender", estimator = "MLR",
              group.equal = c("loadings", "intercepts"))
kable(invariance_table(list(Configural = configural, Metric = metric, Scalar = scalar)))
```

| Model      |   cfi | rmsea |  srmr |  dCFI | dRMSEA | Holds |
|:-----------|------:|------:|------:|------:|-------:|:------|
| Configural | 0.989 | 0.025 | 0.037 |    NA |     NA |       |
| Metric     | 0.990 | 0.024 | 0.038 | 0.001 | -0.001 | yes   |
| Scalar     | 0.990 | 0.023 | 0.039 | 0.000 | -0.001 | yes   |

Scalar invariance holds, so latent means and structural paths can be
compared across gender.

## 7. Structural model with mediation

The hypotheses:

- **H1** PP → WE (+) · **H2** PSS → WE (+) · **H3** WE → CWI (+)
- **H4** WE mediates PP → CWI · **H5** PP → UPB (+) · **H6** PSS → UPB
  (−)

Indirect effects aren’t normally distributed, so test them with
bootstrapped confidence intervals. This uses 1,000 resamples to keep the
render quick; use 5,000 for a paper.

``` r
model_sem <- paste(model_cfa, "
  WE  ~ a1 * PP + a2 * PSS
  CWI ~ b  * WE + c  * PP
  UPB ~ PP + PSS
  indirect := a1 * b
  total    := c + a1 * b
")
set.seed(2026)
fit_sem <- sem(model_sem, data = survey, se = "bootstrap", bootstrap = 1000)
kable(fit_table(fit_sem))
```

| Index      |   Value | Good fit                         |
|:-----------|--------:|:---------------------------------|
| Chi-square | 231.705 |                                  |
| df         | 181.000 |                                  |
| p          |   0.006 | \> .05 (rarely met with large n) |
| CFI        |   0.992 | \>= .95                          |
| TLI        |   0.991 | \>= .95                          |
| RMSEA      |   0.022 | \<= .06                          |
| SRMR       |   0.030 | \<= .08                          |

``` r
est <- parameterEstimates(fit_sem, standardized = TRUE, boot.ci.type = "perc")
paths <- subset(est, op %in% c("~", ":="))
paths$Path <- ifelse(paths$op == "~", paste(paths$rhs, "->", paths$lhs), paths$lhs)
kable(data.frame(Path = paths$Path, beta = round(paths$std.all, 3), B = round(paths$est, 3),
                 `95% CI` = sprintf("[%.3f, %.3f]", paths$ci.lower, paths$ci.upper),
                 p = apa_p(paths$pvalue), check.names = FALSE))
```

| Path        |   beta |      B | 95% CI             | p         |
|:------------|-------:|-------:|:-------------------|:----------|
| PP -\> WE   |  0.340 |  0.326 | \[0.235, 0.424\]   | p \< .001 |
| PSS -\> WE  |  0.460 |  0.453 | \[0.351, 0.559\]   | p \< .001 |
| WE -\> CWI  |  0.573 |  0.537 | \[0.442, 0.633\]   | p \< .001 |
| PP -\> CWI  |  0.156 |  0.140 | \[0.070, 0.218\]   | p \< .001 |
| PP -\> UPB  |  0.392 |  0.362 | \[0.286, 0.460\]   | p \< .001 |
| PSS -\> UPB | -0.314 | -0.297 | \[-0.385, -0.199\] | p \< .001 |
| indirect    |  0.195 |  0.175 | \[0.121, 0.235\]   | p \< .001 |
| total       |  0.351 |  0.316 | \[0.236, 0.403\]   | p \< .001 |

``` r
library(semPlot)
# Node order is PP, PSS, WE, CWI, UPB; place them so no labels collide.
coords <- matrix(c(-1, -0.6,   -1, 0.6,   0, -0.2,   1, -0.6,   1, 0.6), ncol = 2, byrow = TRUE)
draw <- function() semPaths(fit_sem, what = "std", whatLabels = "std", layout = coords,
                            structural = TRUE, residuals = FALSE, edge.label.cex = 1.1,
                            edge.label.position = 0.6,
                            sizeLat = 9, nCharNodes = 0, edge.color = "#2b4c7e", fade = FALSE)
draw()
```

![Standardised structural
model.](analysis_files/figure-commonmark/path-diagram-1.png)

``` r
png("figures/path-diagram.png", width = 1600, height = 900, res = 170); draw(); invisible(dev.off())
```

``` r
ind <- subset(est, label == "indirect")
dir <- subset(est, label == "c")
```

The indirect effect of PP on CWI through WE is 0.175 (95% CI \[0.121,
0.235\]). The interval excludes zero, so H4 is supported. The direct
effect also excludes zero (β = 0.156, 95% CI \[0.07, 0.218\]), so the
mediation is **partial**.

## 8. Moderation: does supervisor support buffer pressure?

Test whether PSS weakens PP → UPB (H7). Latent interactions are possible
in lavaan (`semTools::indProd()` builds double-mean-centred product
indicators), but most papers use mean-centred composite scores, shown
here.

``` r
score <- function(prefix, drop = NULL) rowMeans(survey[setdiff(grep(paste0("^", prefix, "[0-9]$"), names(survey), value = TRUE), drop)])
comp <- data.frame(PP = score("PP"), PSS = score("PSS", "PSS4"), UPB = score("UPB"))
comp$PP_c <- comp$PP - mean(comp$PP)
comp$PSS_c <- comp$PSS - mean(comp$PSS)

mod <- lm(UPB ~ PP_c * PSS_c, data = comp)
kable(round(summary(mod)$coefficients, 3))
```

|             | Estimate | Std. Error | t value | Pr(\>\|t\|) |
|:------------|---------:|-----------:|--------:|------------:|
| (Intercept) |    2.491 |      0.029 |  84.934 |           0 |
| PP_c        |    0.348 |      0.034 |  10.085 |           0 |
| PSS_c       |   -0.263 |      0.034 |  -7.718 |           0 |
| PP_c:PSS_c  |   -0.209 |      0.037 |  -5.711 |           0 |

``` r
sd_pss <- sd(comp$PSS_c)
slopes <- sapply(c(Low = -sd_pss, Mean = 0, High = sd_pss),
                 function(m) unname(coef(mod)["PP_c"] + coef(mod)["PP_c:PSS_c"] * m))
round(slopes, 3)
```

      Low  Mean  High 
    0.528 0.348 0.168 

``` r
pp <- seq(min(comp$PP_c), max(comp$PP_c), length.out = 50)
plot(NULL, xlim = range(pp), ylim = c(1.5, 3.8), xlab = "Performance pressure (centred)",
     ylab = "Predicted UPB", las = 1, bty = "l")
cols <- c(Low = "#c0392b", Mean = "#7f8c8d", High = "#2b4c7e")
for (lvl in names(slopes)) {
  m <- c(Low = -sd_pss, Mean = 0, High = sd_pss)[lvl]
  lines(pp, predict(mod, data.frame(PP_c = pp, PSS_c = m)), lwd = 3, col = cols[lvl])
}
legend("topleft", paste(names(slopes), "support"), col = cols, lwd = 3, bty = "n")
```

![Effect of performance pressure on UPB at low and high supervisor
support.](analysis_files/figure-commonmark/simple-slopes-1.png)

The negative interaction (p \< .001) means the pressure-to-UPB slope is
steepest when support is low (0.53) and flattest when it is high (0.17),
so supervisor support buffers the effect. H7 is supported.

## 9. Reporting template

Adapt this paragraph for your results section. Every number in it is
computed above.

``` r
fm <- fitMeasures(fit_cfa, c("cfi.robust", "tli.robust", "rmsea.robust", "srmr"))
rel <- reliability_table(fit_cfa, survey)
h <- htmt_table(fit_cfa, survey)
```

> The five-factor measurement model fit the data well (CFI = 0.992, TLI
> = 0.991, RMSEA = 0.022, SRMR = 0.029) after one item with a loading
> below .50 (PSS4) was removed. Composite reliability ranged from 0.80
> to 0.89 and AVE from 0.56 to 0.62, supporting convergent validity. All
> HTMT ratios were below .85 (maximum = 0.60), supporting discriminant
> validity. Scalar invariance across gender was established (ΔCFI ≤
> .01). In the structural model, work engagement partially mediated the
> effect of performance pressure on creative work involvement (indirect
> effect = 0.175, 95% bootstrap CI \[0.121, 0.235\]), and perceived
> supervisor support weakened the positive effect of performance
> pressure on unethical pro-organizational behaviour.

## References

- Chen, F. F. (2007). Sensitivity of goodness of fit indexes to lack of
  measurement invariance. *Structural Equation Modeling, 14*(3),
  464–504.
- Hair, J. F., Black, W. C., Babin, B. J., & Anderson, R. E. (2019).
  *Multivariate data analysis* (8th ed.). Cengage.
- Henseler, J., Ringle, C. M., & Sarstedt, M. (2015). A new criterion
  for assessing discriminant validity in variance-based structural
  equation modeling. *Journal of the Academy of Marketing Science,
  43*(1), 115–135.
- Hu, L., & Bentler, P. M. (1999). Cutoff criteria for fit indexes in
  covariance structure analysis. *Structural Equation Modeling, 6*(1),
  1–55.
- Kaiser, H. F. (1974). An index of factorial simplicity.
  *Psychometrika, 39*(1), 31–36.
- Kline, R. B. (2016). *Principles and practice of structural equation
  modeling* (4th ed.). Guilford.
- Podsakoff, P. M., MacKenzie, S. B., Lee, J.-Y., & Podsakoff, N. P.
  (2003). Common method biases in behavioral research. *Journal of
  Applied Psychology, 88*(5), 879–903.
- Rosseel, Y. (2012). lavaan: An R package for structural equation
  modeling. *Journal of Statistical Software, 48*(2), 1–36.
