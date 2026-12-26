# jsurvival

[![R-CMD-check](https://github.com/sbalci/jsurvival/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/sbalci/jsurvival/actions/workflows/R-CMD-check.yaml)
[![pkgdown](https://github.com/sbalci/jsurvival/actions/workflows/pkgdown.yaml/badge.svg)](https://github.com/sbalci/jsurvival/actions/workflows/pkgdown.yaml)
[![Lifecycle:
stable](https://img.shields.io/badge/lifecycle-stable-brightgreen.svg)](https://lifecycle.r-lib.org/articles/stages.html#stable)
[![jamovi](https://img.shields.io/badge/jamovi-module-blue)](https://www.jamovi.org)
[![ClinicoPath](https://img.shields.io/badge/ClinicoPath-survival-orange)](https://www.serdarbalci.com/ClinicoPathJamoviModule/)

## Abstract

**jsurvival** provides time-to-event analyses and data preparation in
jamovi and R, as part of the **ClinicoPath** suite. Its nine analyses
cover Kaplan-Meier estimation, Cox and Fine-Gray regression, exploratory
LASSO Cox modeling, odds ratios, dates and endpoint recoding. Results
support research analysis. Clinical interpretation depends on the
endpoint definition, study design, data quality and model assumptions.

------------------------------------------------------------------------

## 🎯 Key Features & Analysis Suite (9 Analyses)

jsurvival provides **9 dedicated analyses** under the **Survival** menu
in jamovi:

| Analysis | Function | Category | Key Clinical Features |
|:---|:---|:---|:---|
| **Survival Analysis** | `survival` | Core Time-to-Event | Kaplan-Meier estimation, log-rank comparisons between groups, Cox proportional hazards regression, median survival with CIs, survival probabilities at selected times, person-time rates, and risk tables. |
| **Single Arm Survival** | `singlearm` | Cohort Follow-up | Cohort-wide survival analysis for single-arm clinical trials or registry cohorts without an explanatory group; includes milestone survival probabilities and person-time rates. |
| **Multivariable Survival** | `multisurvival` | Advanced Modeling | Multivariable Cox proportional hazards modeling with covariate adjustment, Fine-Gray regression for competing events, hazard ratio forest plots, model diagnostics, and adjusted survival curves. |
| **Continuous Survival** | `survivalcont` | Biomarker Thresholds | Survival analysis for continuous variables and biomarkers; features a data-derived cut-off (maximally selected rank statistic, with a p-value adjusted for the search; it needs independent validation), multiple cut-offs by quantile, recursive, tree or minimum-p methods, and Kaplan-Meier plots by group. |
| **Odds Ratio Analysis** | `oddsratio` | Association Studies | Logistic-regression odds ratios with profile-likelihood confidence intervals, optional Firth penalized estimation, forest plot, prediction nomogram and optional diagnostic metrics. Both outcome levels are named explicitly. |
| **LASSO-Cox Regression** | `lassocox` | High-Dimensional Modeling | L1-penalized Cox regression via glmnet for high-dimensional feature selection (clinical, molecular, genomic), k-fold cross-validation, optimal lambda selection, and coefficient path plots. |
| **Time Interval Calculator** | `timeinterval` | Clinical Data Prep | Robust calculation of follow-up durations from diagnosis and event/censoring dates, supporting days, weeks, months, and years with date sequence and consistency checks. |
| **DateTime Converter** | `datetimeconverter` | Clinical Data Prep | Flexible date and timestamp parsing, standardization, and conversion into standardized temporal formats required for time-to-event analysis. |
| **Outcome Organizer** | `outcomeorganizer` | Endpoint Derivation | Clinical endpoint mapping and standardization, recoding event statuses into analysis-ready indicators for OS, cause-specific, competing-risk, RFS, PFS, DFS, TTP and multistate analyses. |

------------------------------------------------------------------------

## 🚀 Installation

### In jamovi

1.  Open **jamovi** (\>= 2.7.27).
2.  Click the **+** button in the top-right corner → **jamovi library**.
3.  Search for **jsurvival** and install the available library version.

For a release candidate supplied by the maintainer, use **Sideload** in
the module library and select its `.jmo` file. A local candidate may
differ from the library version.

### As an R Package

\
`# Install from GitHub`\
`remotes``::`[`install_github`](https://remotes.r-lib.org/reference/install_github.html)`(``"sbalci/jsurvival"``)`

------------------------------------------------------------------------

## Start with a saved jamovi analysis

1.  In jamovi, open **☰ → Open → Data Library → jsurvival**.
2.  Choose **Survival Analysis: groups and age adjustment**. Select its
    result in the results pane to see the assignments. `time` is in
    months, `event = 1` is an observed event, and `group` is the
    comparison variable.
3.  Inspect the **Risk table** and the 24-month restricted mean survival
    time (RMST). The simulated Control and Treatment groups average
    16.08 and 11.47 event-free months through month 24. The difference
    of 4.61 months is an unadjusted comparison. Change the horizon on a
    copy and compare the areas.
4.  Compare the unadjusted group hazard ratio (1.58) with the
    age-adjusted estimate (1.57). Inspect the log-log plot alongside the
    proportional-hazards diagnostics. Neither the labels nor the fitted
    association establish a treatment effect.

Eleven workbooks contain fifteen saved analyses. Each opens with a short
exercise. Try the Single Arm example to compare survival with cumulative
event probability, or switch off the exploratory cut-off in Continuous
Marker Survival to see how the model behind the residuals changes.
[Saved jamovi
examples](https://www.serdarbalci.com/jsurvival/GUI_EXAMPLES.html)

## 💡 Quick Start (R Interface)

\
[`library`](https://rdrr.io/r/base/library.html)`(`[`jsurvival`](https://github.com/sbalci/ClinicoPathJamoviModule/)`)`\
[`data`](https://rdrr.io/r/utils/data.html)`(``"melanoma"``, package ``=`` ``"jsurvival"``)`\
`# status: 1 = died of melanoma, 2 = alive, 3 = died of other causes. time is in days.`\
`# Other-cause deaths leave the risk set at death in the cause-specific analysis.`\
`# Use competing-risk cumulative incidence to estimate melanoma death probability.`\
\
`# 1. Kaplan-Meier, log-rank and Cox by group`\
`fit`` ``<-`` ``jsurvival``::`[`survival`](https://www.serdarbalci.com/jsurvival/reference/survival.md)`(`\
`  data ``=`` ``melanoma``, elapsedtime ``=`` ``"time"``,`\
`  outcome ``=`` ``"status"``, outcomeLevel ``=`` ``"1"``,`\
`  dod ``=`` ``NULL``, dooc ``=`` ``NULL``, awd ``=`` ``NULL``, awod ``=`` ``NULL``,`\
`  explanatory ``=`` ``"sex"``,`\
`  timetypeoutput ``=`` ``"days"``, cutp ``=`` ``"365, 1095, 1825"`\
`)`\
\
`# 2. Continuous variable, with a data-derived cut-off`\
`cut_fit`` ``<-`` ``jsurvival``::`[`survivalcont`](https://www.serdarbalci.com/jsurvival/reference/survivalcont.md)`(`\
`  data ``=`` ``melanoma``, elapsedtime ``=`` ``"time"``,`\
`  outcome ``=`` ``"status"``, outcomeLevel ``=`` ``"1"``,`\
`  dod ``=`` ``NULL``, dooc ``=`` ``NULL``, awd ``=`` ``NULL``, awod ``=`` ``NULL``,`\
`  contexpl ``=`` ``"age"``, findcut ``=`` ``TRUE``,`\
`  timetypeoutput ``=`` ``"days"``, cutp ``=`` ``"365, 1095, 1825"`\
`)`\
\
`# 3. LASSO Cox`\
[`data`](https://rdrr.io/r/utils/data.html)`(``"lassocox_breast_cancer"``, package ``=`` ``"jsurvival"``)`\
`lasso_fit`` ``<-`` ``jsurvival``::`[`lassocox`](https://www.serdarbalci.com/jsurvival/reference/lassocox.md)`(`\
`  data ``=`` ``lassocox_breast_cancer``, elapsedtime ``=`` ``"survival_months"``,`\
`  outcome ``=`` ``"death"``, outcomeLevel ``=`` ``"Dead"``, censorLevel ``=`` ``"Alive"``,`\
`  explanatory ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``"age"``, ``"tumor_size_cm"``, ``"grade"``, ``"stage"``, ``"lymph_nodes_positive"``,`\
`                  ``"er_status"``, ``"pr_status"``, ``"her2_status"``, ``"ki67_percent"``, ``"lvi"``)``,`\
`  lambda ``=`` ``"lambda.min"`\
`)`

## Before reporting results

- Use one row per independent patient. Recurrent events, repeated
  visits, delayed entry and time-dependent covariates require analyses
  designed for those data.
- DateTime Converter parsing-count percentages use all observations; its
  separate parse rate excludes originally missing values. Successful
  parsing does not establish that the chosen date order is correct.
  Check failed conversions by source row before exporting follow-up.
- Confirm the event value and censoring rule. Missing status or a
  missing death date does not establish that a patient is alive.
  Composite endpoints need time to the **first** qualifying event.
  Supply that time separately to Outcome Organizer. Resolve conflicting
  causes and dates of death before applying event priority or an
  administrative cutoff.
- Precalculated follow-up is used in its supplied unit. Changing **Time
  type in output** does not convert it, and typed time points are read
  in the selected unit (the default `12, 36, 60` is in months; use
  `365, 1095, 1825` for 1, 3 and 5 years in days). Landmark analyses
  (including Time Interval Calculator) retain only times strictly
  greater than the landmark. Subtract it once. When calculating months
  from dates with
  [`timeinterval()`](https://www.serdarbalci.com/jsurvival/reference/timeinterval.md),
  specify `time_basis` explicitly. Calendar anniversaries and fixed
  months of 30.4375 days can give different values.
- Use predictors known at the time origin. Keep follow-up, outcome and
  their derivatives out of predictor, stratification and calibration
  fields. Check the number of complete records and events after
  exclusions.
- A group with no events or complete separation has no estimable Cox
  hazard ratio. Survival Analysis leaves it blank with a note and
  withholds its proportional-hazards test; compare that group with the
  log-rank or pairwise tests.
- Use cumulative incidence for absolute event risk with competing
  events. Report a Cox hazard ratio for a cause-specific hazard, a
  Fine-Gray subdistribution hazard ratio for its regression estimand, or
  a logistic odds ratio for a defined binary endpoint. For diagnostic
  performance, specify the reference outcome and both levels of a
  separate binary test. In R, supply a two-level factor for
  `diagnosticPredictor` when requesting diagnostics and omit it
  otherwise. The ordinary logistic nomogram maps model points to fitted
  probabilities.
- State the increment used for each continuous predictor. If a hazard
  ratio falls outside the numeric range, check the original units and
  refit using a meaningful increment before reporting the effect.
- Treat data-derived cutoffs and LASSO selection as exploratory.
  Preserve the exact cutoff (**Low ≤ cutoff; High \> cutoff**). Lambda
  cross-validation tunes the penalty; displayed C-indices and same-data
  risk groups do not establish validated predictive performance.

The methods and reporting guide includes executable arithmetic checks
and a reporting checklist. Review the release notes and recalculate
analyses saved with earlier versions. [Methods and
reporting](https://www.serdarbalci.com/jsurvival/articles/19-methods-and-reporting.html)
[Release notes](https://www.serdarbalci.com/jsurvival/news/index.html)

For interaction models, both forest styles in Multivariable Survival
display each fitted coefficient, conditioning values and a caption. Read
interaction rows as ratios of hazard ratios. When stratification is
enabled in Multivariable Survival, pooled cross-stratum risk scores are
withheld because baseline hazards differ across strata. Survival
Analysis adjusted curves use the age-adjusted table’s fitted model,
retaining requested baseline and age-group strata. Stratified
standardized curves end at the shortest observed stratum follow-up;
confidence bands for these averages are not provided.

## Example data

The histopathology example illustrates overall survival by
lymphovascular invasion (LVI) in a synthetic cohort. The analysis uses
`OverallTime` in months, `Outcome` with event level `1`, and `LVI` as
the grouping variable. From R, nine datasets are bundled:
`histopathology`, `melanoma`, `data_longitudinal`, and six `lassocox_*`
cohorts (`lassocox_breast_cancer`, `lassocox_cardiovascular`,
`lassocox_genomic`, `lassocox_lung_cancer`, `lassocox_multicollinear`,
and `lassocox_small_cohort`).

The teaching workbooks in `data/` cover every function. Their notes
explain the synthetic study, variable coding, selected settings and how
to interpret the results. Compare LASSO penalty rules, overall-survival
and competing-risk coding, standardized and calendar-aware months, or
ISO text and Excel serial dates. A binary pathology workbook shows
ordinary logistic regression with a prediction nomogram and an
explicitly coded diagnostic test. A separate example shows the safeguard
that applies when Firth estimation is selected. Save any changes to the
teaching files under a new name. [Workbooks and
settings](https://www.serdarbalci.com/jsurvival/GUI_EXAMPLES.html)

------------------------------------------------------------------------

## 📖 Documentation & Resources

- **Module Website & Vignettes**:
  <https://www.serdarbalci.com/jsurvival/>
- **ClinicoPath Umbrella Ecosystem**:
  <https://www.serdarbalci.com/ClinicoPathJamoviModule/>
- **GitHub Repository**: <https://github.com/sbalci/jsurvival/>
- **Issue Tracker**: [GitHub
  Issues](https://github.com/sbalci/ClinicoPathJamoviModule/issues)

------------------------------------------------------------------------

## 📝 Citation

If you use jsurvival in your research or publications, please cite:

``` bibtex
@manual{balci2026clinicopath,
  title  = {ClinicoPath: jamovi Module for Clinicopathological Research},
  author = {Serdar Balci},
  year   = {2026},
  url    = {https://www.serdarbalci.com/ClinicoPathJamoviModule/},
  doi    = {10.5281/zenodo.3997188}
}
```

## 📄 License

This project is licensed under the GPL (\>= 2) License — see the
[LICENSE.md](https://www.serdarbalci.com/jsurvival/LICENSE.md) file for
details.
