Does AI Personalization Drive Engagement in a Recipe App?
================
Sarintorn Lojnsirisilp
พฤศจิกายน 2026

- [Read this first](#read-this-first)
- [1. Question and hypotheses](#1-question-and-hypotheses)
- [2. Data checks](#2-data-checks)
- [3. Measurement model (CFA)](#3-measurement-model-cfa)
- [4. Structural models](#4-structural-models)
  - [Model 1: the core hypotheses (AIQ, PU,
    ENG)](#model-1-the-core-hypotheses-aiq-pu-eng)
  - [Model 2: adding cooking skills as a
    control](#model-2-adding-cooking-skills-as-a-control)
  - [Model 3: where does content quality
    fit?](#model-3-where-does-content-quality-fit)
- [5. Conclusions supported by the
  models](#5-conclusions-supported-by-the-models)
- [6. Limitations](#6-limitations)
- [Appendix A: why CQ needs explicit paths (modification index
  check)](#appendix-a-why-cq-needs-explicit-paths-modification-index-check)
- [Session information](#session-information)

``` r
options(repos = c(CRAN = "https://cloud.r-project.org"))
```

## Read this first

The 200 survey responses in this project were **simulated with
ChatGPT**, not collected from real app users. The project is therefore a
demonstration of an analysis workflow (measurement model, mediation,
model checking), and the findings describe the simulated respondents
only. Nothing here is evidence about real behaviour. The prompt used to
generate the data is in the README.

## 1. Question and hypotheses

Does the perceived quality of an app’s AI personalization (AIQ) increase
user engagement (ENG), and does perceived usefulness (PU) explain how?

- **H1:** AIQ has a direct positive effect on ENG.
- **H2:** AIQ has a positive effect on PU.
- **H3:** PU mediates the effect of AIQ on ENG (indirect effect AIQ,
  then PU, then ENG).

Two further survey constructs are included for comparison and control,
not as part of H1 to H3:

- **CQ (content quality)** is a comparison construct. It lets us check
  that AI personalization quality is statistically distinct from the
  quality of the video content.
- **CS (cooking skills)** is a single item used as a control variable.

Engagement (ENG) is a latent factor measured by usage frequency (FREQ),
time spent (TIME) and two intention items (INTENT1, INTENT2).

## 2. Data checks

``` r
data <- read.csv("data/survey_responses.csv")

items <- list(
  AIQ = c("AIQ1", "AIQ2", "AIQ3"),
  CQ  = c("CQ1", "CQ2", "CQ3"),
  PU  = c("PU1", "PU2", "PU3"),
  ENG = c("FREQ", "TIME", "INTENT1", "INTENT2")
)
all_items <- c(unlist(items), "CS")

stopifnot(nrow(data) == 200, all(unlist(data[all_items]) %in% 1:7))
cat("Respondents:", nrow(data), "\n")
```

    ## Respondents: 200

``` r
cat("Missing values in analysis variables:", sum(is.na(data[all_items])), "\n")
```

    ## Missing values in analysis variables: 0

All 200 responses are complete and every answer lies on the 1 to 7
scale.

``` r
desc <- psych::describe(data[all_items])[, c("n", "mean", "sd", "min", "max", "skew")]
knitr::kable(desc, digits = 2)
```

|         |   n | mean |   sd | min | max |  skew |
|:--------|----:|-----:|-----:|----:|----:|------:|
| AIQ1    | 200 | 5.10 | 1.28 |   2 |   7 | -0.23 |
| AIQ2    | 200 | 5.07 | 1.27 |   2 |   7 | -0.22 |
| AIQ3    | 200 | 5.09 | 1.26 |   2 |   7 | -0.26 |
| CQ1     | 200 | 4.96 | 1.24 |   2 |   7 | -0.14 |
| CQ2     | 200 | 4.97 | 1.25 |   2 |   7 | -0.10 |
| CQ3     | 200 | 4.94 | 1.31 |   1 |   7 | -0.17 |
| PU1     | 200 | 5.15 | 1.06 |   2 |   7 |  0.00 |
| PU2     | 200 | 5.11 | 1.06 |   2 |   7 |  0.07 |
| PU3     | 200 | 5.13 | 1.05 |   2 |   7 | -0.05 |
| FREQ    | 200 | 5.14 | 1.00 |   2 |   7 | -0.13 |
| TIME    | 200 | 5.10 | 1.09 |   2 |   7 | -0.23 |
| INTENT1 | 200 | 5.17 | 1.01 |   3 |   7 |  0.00 |
| INTENT2 | 200 | 5.14 | 1.06 |   2 |   7 | -0.13 |
| CS      | 200 | 5.03 | 1.16 |   1 |   7 | -0.17 |

``` r
long <- pivot_longer(data[all_items], everything(), names_to = "item", values_to = "score")
long$item <- factor(long$item, levels = all_items)

ggplot(long, aes(x = factor(score))) +
  geom_bar(fill = "#4C78A8") +
  facet_wrap(~ item, ncol = 5) +
  labs(title = "Response distribution by item", x = "Response (1 to 7)", y = "Respondents") +
  theme_minimal()
```

![](figures/distributions-1.png)<!-- -->

Responses are bounded, ordinal and concentrated around 5. They are
roughly symmetric but they are not normal in the strict sense. Maximum
likelihood estimation is used below as a standard approach for 7-point
scales, and the ordinal nature of the items is listed under limitations.

``` r
cors <- cor(data[all_items])
cor_long <- as.data.frame(as.table(cors))
names(cor_long) <- c("item1", "item2", "r")

ggplot(cor_long, aes(item1, item2, fill = r)) +
  geom_tile() +
  geom_text(aes(label = sprintf("%.2f", r)), size = 2.4) +
  scale_fill_gradient2(low = "#B2182B", mid = "white", high = "#2166AC",
                       midpoint = 0, limits = c(-1, 1)) +
  labs(title = "Item correlations", x = NULL, y = NULL, fill = "r") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))
```

![](figures/correlations-1.png)<!-- -->

``` r
alpha_tab <- data.frame(
  construct = names(items),
  cronbach_alpha = vapply(
    items, function(x) psych::alpha(data[x], check.keys = FALSE)$total$raw_alpha, numeric(1)
  )
)
knitr::kable(alpha_tab, digits = 3, row.names = FALSE)
```

| construct | cronbach_alpha |
|:----------|---------------:|
| AIQ       |          0.979 |
| CQ        |          0.972 |
| PU        |          0.960 |
| ENG       |          0.976 |

## 3. Measurement model (CFA)

``` r
cfa_model <- '
  AIQ =~ AIQ1 + AIQ2 + AIQ3
  PU  =~ PU1  + PU2  + PU3
  CQ  =~ CQ1  + CQ2  + CQ3
  ENG =~ FREQ + TIME + INTENT1 + INTENT2
'
fit_cfa <- cfa(cfa_model, data = data, estimator = "MLR")

round(fitMeasures(fit_cfa, c("chisq.scaled", "df.scaled", "pvalue.scaled",
                             "cfi.robust", "tli.robust", "rmsea.robust", "srmr")), 3)
```

    ##  chisq.scaled     df.scaled pvalue.scaled    cfi.robust    tli.robust 
    ##        56.874        59.000         0.554         1.000         1.001 
    ##  rmsea.robust          srmr 
    ##         0.000         0.017

``` r
std_load <- subset(standardizedSolution(fit_cfa), op == "=~")

quality <- do.call(rbind, lapply(split(std_load, std_load$lhs), function(df) {
  l <- df$est.std
  data.frame(construct = df$lhs[1],
             min_loading = min(l),
             AVE = mean(l^2),
             sqrt_AVE = sqrt(mean(l^2)),
             composite_reliability = sum(l)^2 / (sum(l)^2 + sum(1 - l^2)))
}))
knitr::kable(quality, digits = 2, row.names = FALSE)
```

| construct | min_loading |  AVE | sqrt_AVE | composite_reliability |
|:----------|------------:|-----:|---------:|----------------------:|
| AIQ       |        0.96 | 0.94 |     0.97 |                  0.98 |
| CQ        |        0.95 | 0.92 |     0.96 |                  0.97 |
| ENG       |        0.94 | 0.91 |     0.95 |                  0.98 |
| PU        |        0.94 | 0.89 |     0.94 |                  0.96 |

``` r
lv_cor <- lavInspect(fit_cfa, "cor.lv")
knitr::kable(round(as.matrix(lv_cor), 2))
```

|     |  AIQ |   PU |   CQ |  ENG |
|:----|-----:|-----:|-----:|-----:|
| AIQ | 1.00 | 0.64 | 0.10 | 0.53 |
| PU  | 0.64 | 1.00 | 0.56 | 0.64 |
| CQ  | 0.10 | 0.56 | 1.00 | 0.35 |
| ENG | 0.53 | 0.64 | 0.35 | 1.00 |

**Reading the output.** The four-factor model fits very well and all
standardized loadings exceed 0.93. Discriminant validity is checked with
the Fornell-Larcker rule, which asks that the square root of each
construct’s AVE exceeds its correlations with other constructs. That
holds here, and the constructs overlap only moderately (latent
correlations of about 0.10 for AIQ and CQ, 0.53 for AIQ and ENG, 0.56
for CQ and PU, 0.64 for AIQ and PU, 0.64 for PU and ENG). The
measurement model is acceptable for the structural step, with the caveat
from section 2 that the near perfect loadings reflect the simulation.

## 4. Structural models

### Model 1: the core hypotheses (AIQ, PU, ENG)

``` r
core_measurement <- '
  AIQ =~ AIQ1 + AIQ2 + AIQ3
  PU  =~ PU1  + PU2  + PU3
  ENG =~ FREQ + TIME + INTENT1 + INTENT2
'

m1 <- paste(core_measurement, '
  PU  ~ a*AIQ
  ENG ~ b*AIQ + c*PU
  indirect := a*c
  total    := b + a*c
')

fit_m1 <- sem(m1, data = data, estimator = "ML", se = "bootstrap", bootstrap = n_boot)
```

``` r
report_fit <- function(fit) round(fitMeasures(fit, c("chisq", "df", "pvalue", "cfi", "tli", "rmsea", "srmr")), 3)

report_paths <- function(fit) {
  pe <- parameterEstimates(fit, boot.ci.type = "perc", standardized = TRUE)
  subset(pe, op %in% c("~", ":="),
         select = c(lhs, op, rhs, est, se, pvalue, ci.lower, ci.upper, std.all))
}

report_fit(fit_m1)
```

    ##  chisq     df pvalue    cfi    tli  rmsea   srmr 
    ## 33.256 32.000  0.406  1.000  0.999  0.014  0.017

``` r
knitr::kable(report_paths(fit_m1), digits = 3, row.names = FALSE)
```

| lhs      | op  | rhs    |   est |    se | pvalue | ci.lower | ci.upper | std.all |
|:---------|:----|:-------|------:|------:|-------:|---------:|---------:|--------:|
| PU       | ~   | AIQ    | 0.511 | 0.046 |  0.000 |    0.422 |    0.600 |   0.638 |
| ENG      | ~   | AIQ    | 0.153 | 0.058 |  0.008 |    0.038 |    0.264 |   0.202 |
| ENG      | ~   | PU     | 0.482 | 0.075 |  0.000 |    0.330 |    0.628 |   0.509 |
| indirect | :=  | a\*c   | 0.246 | 0.046 |  0.000 |    0.161 |    0.344 |   0.325 |
| total    | :=  | b+a\*c | 0.400 | 0.048 |  0.000 |    0.304 |    0.489 |   0.527 |

In this model all three hypotheses are supported. AIQ raises PU
(standardized 0.64), PU raises ENG (0.51), and AIQ keeps a small direct
effect on ENG (0.20). The bootstrapped indirect effect is about 0.25
with a confidence interval well above zero, so roughly 60 percent of
AIQ’s total effect on engagement runs through perceived usefulness.
Model fit is excellent (chi-square about 33 on 32 degrees of freedom).

### Model 2: adding cooking skills as a control

Cooking skill correlates with engagement and also with AI quality
ratings (about 0.26 with AIQ items), so leaving it out can bias the AIQ
paths. This is the model I would report.

``` r
m2 <- paste(core_measurement, '
  PU  ~ a*AIQ + CS
  ENG ~ b*AIQ + c*PU + CS
  indirect := a*c
  total    := b + a*c
')

fit_m2 <- sem(m2, data = data, estimator = "ML", se = "bootstrap", bootstrap = n_boot)
report_fit(fit_m2)
```

    ##  chisq     df pvalue    cfi    tli  rmsea   srmr 
    ## 53.644 40.000  0.073  0.996  0.994  0.041  0.085

``` r
knitr::kable(report_paths(fit_m2), digits = 3, row.names = FALSE)
```

| lhs      | op  | rhs    |    est |    se | pvalue | ci.lower | ci.upper | std.all |
|:---------|:----|:-------|-------:|------:|-------:|---------:|---------:|--------:|
| PU       | ~   | AIQ    |  0.523 | 0.046 |  0.000 |    0.430 |    0.611 |   0.647 |
| PU       | ~   | CS     | -0.051 | 0.056 |  0.358 |   -0.158 |    0.060 |  -0.058 |
| ENG      | ~   | AIQ    |  0.073 | 0.051 |  0.152 |   -0.028 |    0.171 |   0.100 |
| ENG      | ~   | PU     |  0.513 | 0.064 |  0.000 |    0.383 |    0.639 |   0.566 |
| ENG      | ~   | CS     |  0.269 | 0.040 |  0.000 |    0.190 |    0.344 |   0.339 |
| indirect | :=  | a\*c   |  0.268 | 0.041 |  0.000 |    0.190 |    0.351 |   0.366 |
| total    | :=  | b+a\*c |  0.341 | 0.048 |  0.000 |    0.247 |    0.436 |   0.466 |

``` r
semPaths(fit_m2, what = "std", layout = "tree", residuals = FALSE,
         intercepts = FALSE, fade = FALSE, edge.label.cex = 1,
         sizeMan = 5, edge.color = "black")
```

![](figures/sem2-plot-1.png)<!-- -->

**What changes.** Once cooking skill is controlled, the direct effect of
AIQ on ENG shrinks to about 0.07 (standardized 0.10) and is no longer
significant (p about 0.15). Cooking skill itself is a strong positive
predictor of engagement (standardized 0.34, p below 0.001) and is
unrelated to perceived usefulness. The indirect effect through PU stays
large (about 0.27 unstandardized). The pattern is closer to **full
mediation**: in this simulated data, AI personalization matters for
engagement mostly because users find the app useful. The earlier partial
mediation result in Model 1 partly reflected the omitted skill variable.
Fit is good on chi-square, CFI and RMSEA (chi-square 53.6 on 40 degrees
of freedom, p = 0.073, CFI 0.996, RMSEA 0.041). SRMR is 0.085, slightly
above the common 0.08 cutoff, so the fit is acceptable but not flawless.

### Model 3: where does content quality fit?

``` r
m3 <- paste(core_measurement, '
  CQ =~ CQ1 + CQ2 + CQ3
  PU  ~ a*AIQ + CQ + CS
  ENG ~ b*AIQ + c*PU + CQ + CS
  indirect := a*c
')

fit_m3 <- sem(m3, data = data, estimator = "ML")
report_fit(fit_m3)
```

    ##  chisq     df pvalue    cfi    tli  rmsea   srmr 
    ## 79.091 70.000  0.214  0.998  0.997  0.025  0.070

``` r
knitr::kable(subset(parameterEstimates(fit_m3, standardized = TRUE),
                    op %in% c("~", ":="),
                    select = c(lhs, op, rhs, est, se, pvalue, std.all)),
             digits = 3, row.names = FALSE)
```

| lhs      | op  | rhs  |    est |    se | pvalue | std.all |
|:---------|:----|:-----|-------:|------:|-------:|--------:|
| PU       | ~   | AIQ  |  0.484 | 0.037 |  0.000 |   0.597 |
| PU       | ~   | CQ   |  0.433 | 0.040 |  0.000 |   0.499 |
| PU       | ~   | CS   | -0.059 | 0.039 |  0.124 |  -0.067 |
| ENG      | ~   | AIQ  |  0.086 | 0.058 |  0.139 |   0.117 |
| ENG      | ~   | PU   |  0.482 | 0.089 |  0.000 |   0.535 |
| ENG      | ~   | CQ   |  0.029 | 0.057 |  0.612 |   0.037 |
| ENG      | ~   | CS   |  0.267 | 0.042 |  0.000 |   0.336 |
| indirect | :=  | a\*c |  0.233 | 0.046 |  0.000 |   0.319 |

Content quality is a clear predictor of perceived usefulness
(standardized about 0.50) but not of engagement once PU is in the model
(standardized about 0.04, p about 0.6). In other words, in this data
both AI quality and content quality feed usefulness, and usefulness
carries the effect to engagement. AIQ and CQ are nearly uncorrelated
with each other (about 0.10), so they are separate drivers.

## 5. Conclusions supported by the models

1.  In the simulated data, perceived usefulness is the main channel
    linking AI personalization quality to engagement. After controlling
    for cooking skill, the direct path is not significant.
2.  Cooking skill is a strong independent predictor of engagement and is
    unrelated to perceived usefulness.
3.  Content quality and AI personalization quality are distinct
    constructs. Both raise perceived usefulness, and only usefulness is
    directly tied to engagement.
4.  All of this describes associations in simulated data. No causal
    claim is supported.

## 6. Limitations

- **Synthetic data.** The responses were generated by a language model
  prompted only with the items, the scale and a request for variability.
  No relationships between constructs were specified, so the correlation
  structure comes from the generator’s own assumptions. Results show how
  the method behaves, not how users behave.
- **Unrealistic measurement quality.** Loadings above 0.93 and alphas
  above 0.95 inflate every fit index.
- **Cross-sectional design.** Mediation is assumed from theory, not
  established by timing. The same model with reversed arrows would fit
  similarly.
- **Ordinal items.** The 7-point items and the FREQ and TIME categories
  were treated as continuous. A robustness check with an ordinal
  estimator (WLSMV in lavaan) would be a natural next step.
- **Single item control.** Cooking skill has one item, so its
  reliability is unknown.
- **Model refinement on the same data.** See Appendix A.
- **Sample size.** n = 200 is adequate for these models but leaves
  little room for more complex ones.

## Appendix A: why CQ needs explicit paths (modification index check)

A common first specification includes all four constructs but gives CQ
no structural paths. The code below fits that specification and checks
modification indices to see what the data suggest is missing.

``` r
original <- paste(core_measurement, '
  CQ =~ CQ1 + CQ2 + CQ3
  PU  ~ AIQ
  ENG ~ AIQ + PU
')
fit_orig <- sem(original, data = data, estimator = "ML")
round(fitMeasures(fit_orig, c("chisq", "df", "pvalue", "cfi", "rmsea")), 3)
```

    ##   chisq      df  pvalue     cfi   rmsea 
    ## 153.125  61.000   0.000   0.976   0.087

``` r
mi <- modindices(fit_orig, sort. = TRUE)
knitr::kable(head(mi[, c("lhs", "op", "rhs", "mi", "epc")], 6), digits = 2, row.names = FALSE)
```

| lhs | op  | rhs  |    mi |   epc |
|:----|:----|:-----|------:|------:|
| PU  | \~~ | CQ   | 76.73 |  0.60 |
| AIQ | ~   | PU   | 76.73 | -9.45 |
| AIQ | \~~ | PU   | 76.73 | -5.71 |
| AIQ | ~   | ENG  | 23.52 | -4.90 |
| PU1 | \~~ | TIME |  8.50 | -0.03 |
| AIQ | =~  | TIME |  7.58 | -0.06 |

The largest suggestion is a link between PU and CQ. Two ways to add it
are shown below.

``` r
fit_cov <- sem(paste(original, "PU ~~ CQ"), data = data, estimator = "ML")
fit_path <- sem(paste(original, "PU ~ CQ"), data = data, estimator = "ML")

rbind(
  covariance_PU_CQ = fitMeasures(fit_cov,  c("chisq", "df", "cfi", "rmsea")),
  path_CQ_to_PU    = fitMeasures(fit_path, c("chisq", "df", "cfi", "rmsea"))
)
```

    ##                     chisq df cfi rmsea
    ## covariance_PU_CQ 56.42721 60   1     0
    ## path_CQ_to_PU    56.42721 60   1     0

Both versions give the same chi-square (about 56.4 versus 153.1 before),
so they are statistically equivalent models. The fit improvement does
not reveal anything new. It repairs a relationship that the theory
already contained but the starting model left out, and the fix was found
by searching on the same data used to test the model. RMSEA of exactly
0.000 is not a mark of perfection. It occurs whenever chi-square falls
below its degrees of freedom. The three models in section 4 specify CQ
explicitly instead.

## Session information

``` r
sessionInfo()
```

    ## R version 4.5.1 (2025-06-13 ucrt)
    ## Platform: x86_64-w64-mingw32/x64
    ## Running under: Windows 11 x64 (build 26200)
    ## 
    ## Matrix products: default
    ##   LAPACK version 3.12.1
    ## 
    ## locale:
    ## [1] LC_COLLATE=Thai_Thailand.utf8  LC_CTYPE=Thai_Thailand.utf8   
    ## [3] LC_MONETARY=Thai_Thailand.utf8 LC_NUMERIC=C                  
    ## [5] LC_TIME=Thai_Thailand.utf8    
    ## 
    ## time zone: Europe/Paris
    ## tzcode source: internal
    ## 
    ## attached base packages:
    ## [1] stats     graphics  grDevices utils     datasets  methods   base     
    ## 
    ## other attached packages:
    ## [1] semPlot_1.1.7 tidyr_1.3.1   ggplot2_4.0.0 lavaan_0.6-21
    ## 
    ## loaded via a namespace (and not attached):
    ##  [1] tidyselect_1.2.1      psych_2.5.6           dplyr_1.1.4          
    ##  [4] farver_2.1.2          S7_0.2.0              fastmap_1.2.0        
    ##  [7] OpenMx_2.22.10        XML_3.99-0.20         digest_0.6.37        
    ## [10] rpart_4.1.24          mi_1.2                lifecycle_1.0.4      
    ## [13] cluster_2.1.8.1       magrittr_2.0.4        compiler_4.5.1       
    ## [16] rlang_1.1.6           Hmisc_5.2-4           tools_4.5.1          
    ## [19] igraph_2.2.1          yaml_2.3.10           data.table_1.17.8    
    ## [22] knitr_1.50            labeling_0.4.3        htmlwidgets_1.6.4    
    ## [25] mnormt_2.1.1          plyr_1.8.9            RColorBrewer_1.1-3   
    ## [28] abind_1.4-8           withr_3.0.2           foreign_0.8-90       
    ## [31] purrr_1.1.0           nnet_7.3-20           grid_4.5.1           
    ## [34] stats4_4.5.1          xtable_1.8-4          colorspace_2.1-2     
    ## [37] gtools_3.9.5          scales_1.4.0          MASS_7.3-65          
    ## [40] cli_3.6.5             rmarkdown_2.30        reformulas_0.4.2     
    ## [43] generics_0.1.4        RcppParallel_5.1.11-1 rstudioapi_0.17.1    
    ## [46] reshape2_1.4.5        pbapply_1.7-4         minqa_1.2.8          
    ## [49] stringr_1.5.2         splines_4.5.1         parallel_4.5.1       
    ## [52] base64enc_0.1-3       vctrs_0.6.5           boot_1.3-32          
    ## [55] Matrix_1.7-3          carData_3.0-5         glasso_1.11          
    ## [58] Formula_1.2-5         htmlTable_2.4.3       jpeg_0.1-11          
    ## [61] qgraph_1.9.8          glue_1.8.0            nloptr_2.2.1         
    ## [64] stringi_1.8.7         sem_3.1-16            gtable_0.3.6         
    ## [67] quadprog_1.5-8        lme4_1.1-37           tibble_3.3.0         
    ## [70] lisrelToR_0.3         pillar_1.11.1         htmltools_0.5.8.1    
    ## [73] R6_2.6.1              Rdpack_2.6.4          evaluate_1.0.5       
    ## [76] pbivnorm_0.6.0        lattice_0.22-7        rbibutils_2.4        
    ## [79] png_0.1-8             backports_1.5.0       rockchalk_1.8.157    
    ## [82] kutils_1.73           openxlsx_4.2.8.1      arm_1.14-4           
    ## [85] corpcor_1.6.10        fdrtool_1.2.18        Rcpp_1.1.0           
    ## [88] zip_2.3.3             coda_0.19-4.1         gridExtra_2.3        
    ## [91] nlme_3.1-168          checkmate_2.3.3       xfun_0.53            
    ## [94] pkgconfig_2.0.3
