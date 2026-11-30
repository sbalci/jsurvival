# jSurvival 14: Comparing Survival Outcomes Between Groups

## Introduction

Comparing survival outcomes between different groups is a fundamental
aspect of clinical research and oncology studies. The
**comparingsurvival** function in jSurvival provides comprehensive tools
for performing group-wise survival comparisons using Kaplan-Meier
estimation and log-rank tests, with enhanced visualization capabilities.

**Learning Objectives:**

- Master group-wise survival comparisons using Kaplan-Meier methods
- Interpret log-rank test results and statistical significance
- Create publication-ready survival curves with group stratification
- Understand hazard ratios and median survival differences
- Apply proper statistical methodology for survival group comparisons
- Identify when survival differences are clinically meaningful

### Module Overview

The **comparingsurvival** function provides:

#### 1. **Statistical Methods**

- **Kaplan-Meier Estimation**: Non-parametric survival curves for each
  group
- **Log-rank Test**: Statistical comparison of survival distributions
- **Hazard Ratio Estimation**: Measure of relative risk between groups
- **Confidence Intervals**: Uncertainty quantification for survival
  estimates

#### 2. **Visualization Features**

- **Survival Curves**: Group-stratified Kaplan-Meier plots
- **Risk Tables**: Number at risk at specified time points
- **Confidence Bands**: Visual representation of estimation uncertainty
- **Statistical Annotations**: P-values and test statistics on plots

#### 3. **Clinical Applications**

- **Treatment Comparisons**: Compare therapeutic interventions
- **Biomarker Stratification**: Evaluate prognostic markers
- **Risk Group Analysis**: Compare different risk categories
- **Subgroup Analysis**: Examine specific patient populations

\
[`library`](https://rdrr.io/r/base/library.html)`(``ClinicoPath``)`\
[`library`](https://rdrr.io/r/base/library.html)`(`[`survival`](https://github.com/therneau/survival)`)`\
[`library`](https://rdrr.io/r/base/library.html)`(`[`dplyr`](https://dplyr.tidyverse.org)`)`

## Getting Started

### Sample Data Overview

We’ll use comprehensive clinical datasets to demonstrate survival
comparisons across different scenarios.

\
`# Load clinical survival data`\
[`data`](https://rdrr.io/r/utils/data.html)`(``ihc_molecular_comprehensive``)`\
\
`# Dataset overview`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"Dataset dimensions:"``, `[`nrow`](https://rdrr.io/r/base/nrow.html)`(``ihc_molecular_comprehensive``)``, ``"×"``, `[`ncol`](https://rdrr.io/r/base/nrow.html)`(``ihc_molecular_comprehensive``)``, ``"\n"``)`\
\
`# Key survival variables`\
`survival_vars`` ``<-`` `[`c`](https://rdrr.io/r/base/c.html)`(``"Overall_Survival_Months"``, ``"Death_Event"``, ``"PFS_Months"``, ``"Progression_Event"``)`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"Survival variables:"``, `[`paste`](https://rdrr.io/r/base/paste.html)`(``survival_vars``, collapse ``=`` ``", "``)``, ``"\n"``)`\
\
`# Grouping variables for comparison`\
`grouping_vars`` ``<-`` `[`c`](https://rdrr.io/r/base/c.html)`(``"EGFR_Mutation"``, ``"Grade"``, ``"MSI_Status"``, ``"HER2_IHC"``)`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"Grouping variables:"``, `[`paste`](https://rdrr.io/r/base/paste.html)`(``grouping_vars``, collapse ``=`` ``", "``)``, ``"\n"``)`\
\
`# Basic survival statistics by key groups`\
`survival_by_egfr`` ``<-`` ``ihc_molecular_comprehensive`` `[`%>%`](https://www.serdarbalci.com/jsurvival/reference/pipe.md)\
`  `[`group_by`](https://dplyr.tidyverse.org/reference/group_by.html)`(``EGFR_Mutation``)`` `[`%>%`](https://www.serdarbalci.com/jsurvival/reference/pipe.md)\
`  `[`summarise`](https://dplyr.tidyverse.org/reference/summarise.html)`(`\
`    n ``=`` `[`n`](https://dplyr.tidyverse.org/reference/context.html)`(``)``,`\
`    events ``=`` `[`sum`](https://rdrr.io/r/base/sum.html)`(``Death_Event``)``,`\
`    event_rate ``=`` `[`round`](https://rdrr.io/r/base/Round.html)`(`[`mean`](https://rdrr.io/r/base/mean.html)`(``Death_Event``)`` ``*`` ``100``, ``1``)``,`\
`    median_survival ``=`` `[`median`](https://rdrr.io/r/stats/median.html)`(``Overall_Survival_Months``)``,`\
`    .groups ``=`` ``'drop'`\
`  ``)`\
\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"\nSurvival by EGFR Mutation Status:\n"``)`\
[`print`](https://rdrr.io/r/base/print.html)`(``survival_by_egfr``)`

## Core Functionality

### 1. Basic Survival Comparison

Fundamental two-group survival comparison.

\
`# Basic Survival Comparison Example`\
`# In jamovi: jSurvival > Comparing Survival`\
\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"Basic Survival Comparison: EGFR Mutation Status\n"``)`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"===============================================\n\n"``)`\
\
`if``(`[`requireNamespace`](https://rdrr.io/r/base/ns-load.html)`(``"survival"``, quietly ``=`` ``TRUE``)``)`` ``{`\
`  `[`library`](https://rdrr.io/r/base/library.html)`(`[`survival`](https://github.com/therneau/survival)`)`\
`  `\
`  ``# Create survival object`\
`  ``surv_obj`` ``<-`` `[`Surv`](https://rdrr.io/pkg/survival/man/Surv.html)`(``ihc_molecular_comprehensive``$``Overall_Survival_Months``,`\
`                   ``ihc_molecular_comprehensive``$``Death_Event``)`\
`  `\
`  ``# Kaplan-Meier analysis by EGFR status`\
`  ``km_egfr`` ``<-`` `[`survfit`](https://rdrr.io/pkg/survival/man/survfit.html)`(``surv_obj`` ``~`` ``EGFR_Mutation``, data ``=`` ``ihc_molecular_comprehensive``)`\
`  `\
`  `[`cat`](https://rdrr.io/r/base/cat.html)`(``"Survival Summary by EGFR Status:\n"``)`\
`  ``summary_table`` ``<-`` `[`summary`](https://rdrr.io/r/base/summary.html)`(``km_egfr``, times ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``12``, ``24``, ``36``, ``48``, ``60``)``)``$``table`\
`  `[`print`](https://rdrr.io/r/base/print.html)`(``summary_table``)`\
`  `\
`  ``# Extract median survival times`\
`  ``median_survivals`` ``<-`` `[`summary`](https://rdrr.io/r/base/summary.html)`(``km_egfr``)``$``table``[``, ``"median"``]`\
`  `[`names`](https://rdrr.io/r/base/names.html)`(``median_survivals``)`` ``<-`` `[`c`](https://rdrr.io/r/base/c.html)`(``"EGFR Negative"``, ``"EGFR Positive"``)`\
`  `\
`  `[`cat`](https://rdrr.io/r/base/cat.html)`(``"\nMedian Survival Times:\n"``)`\
`  ``for``(``i`` ``in`` ``1``:`[`length`](https://rdrr.io/r/base/length.html)`(``median_survivals``)``)`` ``{`\
`    `[`cat`](https://rdrr.io/r/base/cat.html)`(`[`names`](https://rdrr.io/r/base/names.html)`(``median_survivals``)``[``i``]``, ``":"``, ``median_survivals``[``i``]``, ``"months\n"``)`\
`  ``}`\
`  `\
`  ``# Calculate survival difference`\
`  ``survival_diff`` ``<-`` `[`abs`](https://rdrr.io/r/base/MathFun.html)`(`[`diff`](https://rdrr.io/r/base/diff.html)`(``median_survivals``)``)`\
`  `[`cat`](https://rdrr.io/r/base/cat.html)`(``"Difference in median survival:"``, `[`round`](https://rdrr.io/r/base/Round.html)`(``survival_diff``, ``1``)``, ``"months\n"``)`\
`  `\
`  ``# Log-rank test`\
`  ``logrank_test`` ``<-`` `[`survdiff`](https://rdrr.io/pkg/survival/man/survdiff.html)`(``surv_obj`` ``~`` ``EGFR_Mutation``, data ``=`` ``ihc_molecular_comprehensive``)`\
`  ``chi_square`` ``<-`` ``logrank_test``$``chisq`\
`  ``p_value`` ``<-`` ``1`` ``-`` `[`pchisq`](https://rdrr.io/r/stats/Chisquare.html)`(``chi_square``, ``1``)`\
`  `\
`  `[`cat`](https://rdrr.io/r/base/cat.html)`(``"\nLog-rank Test Results:\n"``)`\
`  `[`cat`](https://rdrr.io/r/base/cat.html)`(``"Chi-square statistic:"``, `[`round`](https://rdrr.io/r/base/Round.html)`(``chi_square``, ``3``)``, ``"\n"``)`\
`  `[`cat`](https://rdrr.io/r/base/cat.html)`(``"P-value:"``, `[`round`](https://rdrr.io/r/base/Round.html)`(``p_value``, ``4``)``, ``"\n"``)`\
`  `[`cat`](https://rdrr.io/r/base/cat.html)`(``"Degrees of freedom: 1\n"``)`\
`  `\
`  ``# Statistical interpretation`\
`  ``if``(``p_value`` ``<`` ``0.001``)`` ``{`\
`    `[`cat`](https://rdrr.io/r/base/cat.html)`(``"Interpretation: Highly significant difference (p < 0.001)\n"``)`\
`  ``}`` ``else`` ``if``(``p_value`` ``<`` ``0.01``)`` ``{`\
`    `[`cat`](https://rdrr.io/r/base/cat.html)`(``"Interpretation: Highly significant difference (p < 0.01)\n"``)`\
`  ``}`` ``else`` ``if``(``p_value`` ``<`` ``0.05``)`` ``{`\
`    `[`cat`](https://rdrr.io/r/base/cat.html)`(``"Interpretation: Significant difference (p < 0.05)\n"``)`\
`  ``}`` ``else`` ``{`\
`    `[`cat`](https://rdrr.io/r/base/cat.html)`(``"Interpretation: No significant difference (p >= 0.05)\n"``)`\
`  ``}`\
`  `\
`  ``# Effect size (hazard ratio approximation)`\
`  ``cox_simple`` ``<-`` `[`coxph`](https://rdrr.io/pkg/survival/man/coxph.html)`(``surv_obj`` ``~`` ``EGFR_Mutation``, data ``=`` ``ihc_molecular_comprehensive``)`\
`  ``hr`` ``<-`` `[`exp`](https://rdrr.io/r/base/Log.html)`(``cox_simple``$``coefficients``)`\
`  ``hr_ci`` ``<-`` `[`exp`](https://rdrr.io/r/base/Log.html)`(`[`confint`](https://rdrr.io/r/stats/confint.html)`(``cox_simple``)``)`\
`  `\
`  `[`cat`](https://rdrr.io/r/base/cat.html)`(``"\nHazard Ratio Analysis:\n"``)`\
`  `[`cat`](https://rdrr.io/r/base/cat.html)`(``"Hazard Ratio:"``, `[`round`](https://rdrr.io/r/base/Round.html)`(``hr``, ``2``)``, ``"\n"``)`\
`  `[`cat`](https://rdrr.io/r/base/cat.html)`(``"95% Confidence Interval:"``, `[`round`](https://rdrr.io/r/base/Round.html)`(``hr_ci``[``1``]``, ``2``)``, ``"-"``, `[`round`](https://rdrr.io/r/base/Round.html)`(``hr_ci``[``2``]``, ``2``)``, ``"\n"``)`\
`  `\
`  ``if``(``hr`` ``>`` ``1``)`` ``{`\
`    `[`cat`](https://rdrr.io/r/base/cat.html)`(``"Interpretation: EGFR positive patients have"``, `[`round`](https://rdrr.io/r/base/Round.html)`(``hr``, ``2``)``, ``"times higher hazard of death\n"``)`\
`  ``}`` ``else`` ``{`\
`    `[`cat`](https://rdrr.io/r/base/cat.html)`(``"Interpretation: EGFR positive patients have"``, `[`round`](https://rdrr.io/r/base/Round.html)`(``1``/``hr``, ``2``)``, ``"times lower hazard of death\n"``)`\
`  ``}`\
`}`

### 2. Multi-Group Comparison

Compare survival across multiple groups simultaneously.

\
`# Multi-Group Survival Comparison`\
`# Comparing across tumor grades`\
\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"\nMulti-Group Survival Comparison: Tumor Grade\n"``)`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"===========================================\n\n"``)`\
\
`if``(`[`requireNamespace`](https://rdrr.io/r/base/ns-load.html)`(``"survival"``, quietly ``=`` ``TRUE``)``)`` ``{`\
`  ``# Survival by tumor grade (3 groups)`\
`  ``km_grade`` ``<-`` `[`survfit`](https://rdrr.io/pkg/survival/man/survfit.html)`(``surv_obj`` ``~`` ``Grade``, data ``=`` ``ihc_molecular_comprehensive``)`\
`  `\
`  `[`cat`](https://rdrr.io/r/base/cat.html)`(``"Survival Summary by Tumor Grade:\n"``)`\
`  ``grade_summary`` ``<-`` `[`summary`](https://rdrr.io/r/base/summary.html)`(``km_grade``, times ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``12``, ``24``, ``36``, ``48``, ``60``)``)``$``table`\
`  `[`print`](https://rdrr.io/r/base/print.html)`(``grade_summary``)`\
`  `\
`  ``# Median survival by grade`\
`  ``grade_medians`` ``<-`` `[`summary`](https://rdrr.io/r/base/summary.html)`(``km_grade``)``$``table``[``, ``"median"``]`\
`  ``grade_names`` ``<-`` `[`paste`](https://rdrr.io/r/base/paste.html)`(``"Grade"``, ``1``:`[`length`](https://rdrr.io/r/base/length.html)`(``grade_medians``)``)`\
`  `[`names`](https://rdrr.io/r/base/names.html)`(``grade_medians``)`` ``<-`` ``grade_names`\
`  `\
`  `[`cat`](https://rdrr.io/r/base/cat.html)`(``"\nMedian Survival by Grade:\n"``)`\
`  ``for``(``i`` ``in`` ``1``:`[`length`](https://rdrr.io/r/base/length.html)`(``grade_medians``)``)`` ``{`\
`    `[`cat`](https://rdrr.io/r/base/cat.html)`(`[`names`](https://rdrr.io/r/base/names.html)`(``grade_medians``)``[``i``]``, ``":"``, ``grade_medians``[``i``]``, ``"months\n"``)`\
`  ``}`\
`  `\
`  ``# Overall log-rank test`\
`  ``logrank_grade`` ``<-`` `[`survdiff`](https://rdrr.io/pkg/survival/man/survdiff.html)`(``surv_obj`` ``~`` ``Grade``, data ``=`` ``ihc_molecular_comprehensive``)`\
`  ``chi_square_grade`` ``<-`` ``logrank_grade``$``chisq`\
`  ``df_grade`` ``<-`` `[`length`](https://rdrr.io/r/base/length.html)`(`[`unique`](https://rdrr.io/r/base/unique.html)`(``ihc_molecular_comprehensive``$``Grade``)``)`` ``-`` ``1`\
`  ``p_value_grade`` ``<-`` ``1`` ``-`` `[`pchisq`](https://rdrr.io/r/stats/Chisquare.html)`(``chi_square_grade``, ``df_grade``)`\
`  `\
`  `[`cat`](https://rdrr.io/r/base/cat.html)`(``"\nOverall Log-rank Test:\n"``)`\
`  `[`cat`](https://rdrr.io/r/base/cat.html)`(``"Chi-square statistic:"``, `[`round`](https://rdrr.io/r/base/Round.html)`(``chi_square_grade``, ``3``)``, ``"\n"``)`\
`  `[`cat`](https://rdrr.io/r/base/cat.html)`(``"Degrees of freedom:"``, ``df_grade``, ``"\n"``)`\
`  `[`cat`](https://rdrr.io/r/base/cat.html)`(``"P-value:"``, `[`round`](https://rdrr.io/r/base/Round.html)`(``p_value_grade``, ``4``)``, ``"\n"``)`\
`  `\
`  ``# Pairwise comparisons (if overall test is significant)`\
`  ``if``(``p_value_grade`` ``<`` ``0.05``)`` ``{`\
`    `[`cat`](https://rdrr.io/r/base/cat.html)`(``"\nPairwise Comparisons:\n"``)`\
`    ``grades`` ``<-`` `[`unique`](https://rdrr.io/r/base/unique.html)`(``ihc_molecular_comprehensive``$``Grade``)`\
`    ``grades`` ``<-`` ``grades``[``!`[`is.na`](https://rdrr.io/r/base/NA.html)`(``grades``)``]`\
`    `\
`    ``for``(``i`` ``in`` ``1``:``(`[`length`](https://rdrr.io/r/base/length.html)`(``grades``)``-``1``)``)`` ``{`\
`      ``for``(``j`` ``in`` ``(``i``+``1``)``:`[`length`](https://rdrr.io/r/base/length.html)`(``grades``)``)`` ``{`\
`        ``grade_subset`` ``<-`` ``ihc_molecular_comprehensive``[``ihc_molecular_comprehensive``$``Grade`` `[`%in%`](https://rdrr.io/r/base/match.html)` `[`c`](https://rdrr.io/r/base/c.html)`(``grades``[``i``]``, ``grades``[``j``]``)``, ``]`\
`        ``if``(`[`nrow`](https://rdrr.io/r/base/nrow.html)`(``grade_subset``)`` ``>`` ``0``)`` ``{`\
`          ``surv_subset`` ``<-`` `[`Surv`](https://rdrr.io/pkg/survival/man/Surv.html)`(``grade_subset``$``Overall_Survival_Months``, ``grade_subset``$``Death_Event``)`\
`          ``logrank_pair`` ``<-`` `[`survdiff`](https://rdrr.io/pkg/survival/man/survdiff.html)`(``surv_subset`` ``~`` ``Grade``, data ``=`` ``grade_subset``)`\
`          ``p_pair`` ``<-`` ``1`` ``-`` `[`pchisq`](https://rdrr.io/r/stats/Chisquare.html)`(``logrank_pair``$``chisq``, ``1``)`\
`          `\
`          `[`cat`](https://rdrr.io/r/base/cat.html)`(`[`paste0`](https://rdrr.io/r/base/paste.html)`(``"Grade "``, ``grades``[``i``]``, ``" vs Grade "``, ``grades``[``j``]``, ``": p = "``, `[`round`](https://rdrr.io/r/base/Round.html)`(``p_pair``, ``4``)``, ``"\n"``)``)`\
`        ``}`\
`      ``}`\
`    ``}`\
`  ``}`\
`  `\
`  ``# Clinical significance assessment`\
`  ``max_diff`` ``<-`` `[`max`](https://rdrr.io/r/base/Extremes.html)`(``grade_medians``, na.rm ``=`` ``TRUE``)`` ``-`` `[`min`](https://rdrr.io/r/base/Extremes.html)`(``grade_medians``, na.rm ``=`` ``TRUE``)`\
`  `[`cat`](https://rdrr.io/r/base/cat.html)`(``"\nClinical Significance:\n"``)`\
`  `[`cat`](https://rdrr.io/r/base/cat.html)`(``"Range of median survivals:"``, `[`round`](https://rdrr.io/r/base/Round.html)`(``max_diff``, ``1``)``, ``"months\n"``)`\
`  `\
`  ``if``(``max_diff`` ``>=`` ``12``)`` ``{`\
`    `[`cat`](https://rdrr.io/r/base/cat.html)`(``"Interpretation: Clinically meaningful difference (>=12 months)\n"``)`\
`  ``}`` ``else`` ``if``(``max_diff`` ``>=`` ``6``)`` ``{`\
`    `[`cat`](https://rdrr.io/r/base/cat.html)`(``"Interpretation: Moderate clinical difference (6-12 months)\n"``)`\
`  ``}`` ``else`` ``{`\
`    `[`cat`](https://rdrr.io/r/base/cat.html)`(``"Interpretation: Limited clinical difference (<6 months)\n"``)`\
`  ``}`\
`}`

### 3. Biomarker Stratification Analysis

Evaluate survival differences by molecular biomarkers.

\
`# Biomarker-Based Survival Stratification`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"\nBiomarker Stratification Analysis\n"``)`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"=================================\n\n"``)`\
\
`# Multiple biomarker analysis`\
`biomarkers`` ``<-`` `[`list`](https://rdrr.io/r/base/list.html)`(`\
`  ``"MSI_Status"`` ``=`` ``"Microsatellite Instability"``,`\
`  ``"HER2_IHC"`` ``=`` ``"HER2 Expression"``,`\
`  ``"EGFR_Mutation"`` ``=`` ``"EGFR Mutation Status"`\
`)`\
\
`biomarker_results`` ``<-`` `[`list`](https://rdrr.io/r/base/list.html)`(``)`\
\
`for``(``biomarker`` ``in`` `[`names`](https://rdrr.io/r/base/names.html)`(``biomarkers``)``)`` ``{`\
`  `[`cat`](https://rdrr.io/r/base/cat.html)`(`[`paste0`](https://rdrr.io/r/base/paste.html)`(``"Analysis: "``, ``biomarkers``[[``biomarker``]``]``, ``" ("``, ``biomarker``, ``")\n"``)``)`\
`  `[`cat`](https://rdrr.io/r/base/cat.html)`(`[`paste0`](https://rdrr.io/r/base/paste.html)`(`[`rep`](https://rdrr.io/r/base/rep.html)`(``"-"``, `[`nchar`](https://rdrr.io/r/base/nchar.html)`(``biomarkers``[[``biomarker``]``]``)`` ``+`` `[`nchar`](https://rdrr.io/r/base/nchar.html)`(``biomarker``)`` ``+`` ``12``)``, collapse ``=`` ``""``)``, ``"\n"``)`\
`  `\
`  ``# Filter out missing values`\
`  ``complete_data`` ``<-`` ``ihc_molecular_comprehensive``[``!`[`is.na`](https://rdrr.io/r/base/NA.html)`(``ihc_molecular_comprehensive``[[``biomarker``]``]``)``, ``]`\
`  `\
`  ``if``(`[`nrow`](https://rdrr.io/r/base/nrow.html)`(``complete_data``)`` ``>`` ``0``)`` ``{`\
`    ``# Survival analysis`\
`    ``surv_bio`` ``<-`` `[`Surv`](https://rdrr.io/pkg/survival/man/Surv.html)`(``complete_data``$``Overall_Survival_Months``, ``complete_data``$``Death_Event``)`\
`    ``formula_str`` ``<-`` `[`paste`](https://rdrr.io/r/base/paste.html)`(``"surv_bio ~"``, ``biomarker``)`\
`    ``km_bio`` ``<-`` `[`survfit`](https://rdrr.io/pkg/survival/man/survfit.html)`(`[`as.formula`](https://rdrr.io/r/stats/formula.html)`(``formula_str``)``, data ``=`` ``complete_data``)`\
`    `\
`    ``# Summary statistics`\
`    ``bio_summary`` ``<-`` `[`summary`](https://rdrr.io/r/base/summary.html)`(``km_bio``)``$``table`\
`    `[`print`](https://rdrr.io/r/base/print.html)`(``bio_summary``)`\
`    `\
`    ``# Log-rank test`\
`    ``logrank_bio`` ``<-`` `[`survdiff`](https://rdrr.io/pkg/survival/man/survdiff.html)`(`[`as.formula`](https://rdrr.io/r/stats/formula.html)`(``formula_str``)``, data ``=`` ``complete_data``)`\
`    ``p_bio`` ``<-`` ``1`` ``-`` `[`pchisq`](https://rdrr.io/r/stats/Chisquare.html)`(``logrank_bio``$``chisq``, `[`nrow`](https://rdrr.io/r/base/nrow.html)`(``bio_summary``)`` ``-`` ``1``)`\
`    `\
`    `[`cat`](https://rdrr.io/r/base/cat.html)`(``"Log-rank test p-value:"``, `[`round`](https://rdrr.io/r/base/Round.html)`(``p_bio``, ``4``)``, ``"\n"``)`\
`    `\
`    ``# Cox regression for hazard ratio`\
`    ``cox_bio`` ``<-`` `[`coxph`](https://rdrr.io/pkg/survival/man/coxph.html)`(`[`as.formula`](https://rdrr.io/r/stats/formula.html)`(``formula_str``)``, data ``=`` ``complete_data``)`\
`    ``hr_bio`` ``<-`` `[`exp`](https://rdrr.io/r/base/Log.html)`(``cox_bio``$``coefficients``)`\
`    `\
`    ``if``(`[`length`](https://rdrr.io/r/base/length.html)`(``hr_bio``)`` ``==`` ``1``)`` ``{``  ``# Binary biomarker`\
`      ``hr_ci_bio`` ``<-`` `[`exp`](https://rdrr.io/r/base/Log.html)`(`[`confint`](https://rdrr.io/r/stats/confint.html)`(``cox_bio``)``)`\
`      `[`cat`](https://rdrr.io/r/base/cat.html)`(``"Hazard Ratio:"``, `[`round`](https://rdrr.io/r/base/Round.html)`(``hr_bio``, ``2``)``, ``"(95% CI:"``, `[`round`](https://rdrr.io/r/base/Round.html)`(``hr_ci_bio``[``1``]``, ``2``)``, ``"-"``, `[`round`](https://rdrr.io/r/base/Round.html)`(``hr_ci_bio``[``2``]``, ``2``)``, ``")\n"``)`\
`    ``}`\
`    `\
`    ``# Store results`\
`    ``biomarker_results``[[``biomarker``]``]`` ``<-`` `[`list`](https://rdrr.io/r/base/list.html)`(`\
`      p_value ``=`` ``p_bio``,`\
`      significant ``=`` ``p_bio`` ``<`` ``0.05``,`\
`      summary ``=`` ``bio_summary`\
`    ``)`\
`    `\
`    ``# Interpretation`\
`    ``if``(``p_bio`` ``<`` ``0.001``)`` ``{`\
`      `[`cat`](https://rdrr.io/r/base/cat.html)`(``"Result: Highly significant prognostic biomarker (p < 0.001)\n"``)`\
`    ``}`` ``else`` ``if``(``p_bio`` ``<`` ``0.01``)`` ``{`\
`      `[`cat`](https://rdrr.io/r/base/cat.html)`(``"Result: Highly significant prognostic biomarker (p < 0.01)\n"``)`\
`    ``}`` ``else`` ``if``(``p_bio`` ``<`` ``0.05``)`` ``{`\
`      `[`cat`](https://rdrr.io/r/base/cat.html)`(``"Result: Significant prognostic biomarker (p < 0.05)\n"``)`\
`    ``}`` ``else`` ``{`\
`      `[`cat`](https://rdrr.io/r/base/cat.html)`(``"Result: Not a significant prognostic biomarker (p >= 0.05)\n"``)`\
`    ``}`\
`  ``}`` ``else`` ``{`\
`    `[`cat`](https://rdrr.io/r/base/cat.html)`(``"Insufficient data for analysis\n"``)`\
`    ``biomarker_results``[[``biomarker``]``]`` ``<-`` `[`list`](https://rdrr.io/r/base/list.html)`(``p_value ``=`` ``NA``, significant ``=`` ``FALSE``)`\
`  ``}`\
`  `\
`  `[`cat`](https://rdrr.io/r/base/cat.html)`(``"\n"``)`\
`}`\
\
`# Summary of biomarker findings`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"Biomarker Analysis Summary:\n"``)`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"===========================\n"``)`\
`significant_biomarkers`` ``<-`` `[`names`](https://rdrr.io/r/base/names.html)`(``biomarker_results``)``[`[`sapply`](https://rdrr.io/r/base/lapply.html)`(``biomarker_results``, ``function``(``x``)`` ``x``$``significant``)``]`\
`if``(`[`length`](https://rdrr.io/r/base/length.html)`(``significant_biomarkers``)`` ``>`` ``0``)`` ``{`\
`  `[`cat`](https://rdrr.io/r/base/cat.html)`(``"Significant prognostic biomarkers:\n"``)`\
`  ``for``(``bio`` ``in`` ``significant_biomarkers``)`` ``{`\
`    ``p_val`` ``<-`` ``biomarker_results``[[``bio``]``]``$``p_value`\
`    `[`cat`](https://rdrr.io/r/base/cat.html)`(`[`paste0`](https://rdrr.io/r/base/paste.html)`(``"- "``, ``biomarkers``[[``bio``]``]``, ``" (p = "``, `[`round`](https://rdrr.io/r/base/Round.html)`(``p_val``, ``4``)``, ``")\n"``)``)`\
`  ``}`\
`}`` ``else`` ``{`\
`  `[`cat`](https://rdrr.io/r/base/cat.html)`(``"No significant prognostic biomarkers identified\n"``)`\
`}`

## Advanced Applications

### 4. Time-to-Progression Analysis

Compare progression-free survival between groups.

\
`# Time-to-Progression Comparison`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"\nProgression-Free Survival Analysis\n"``)`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"==================================\n\n"``)`\
\
`if``(`[`requireNamespace`](https://rdrr.io/r/base/ns-load.html)`(``"survival"``, quietly ``=`` ``TRUE``)``)`` ``{`\
`  ``# Create PFS survival object`\
`  ``pfs_surv`` ``<-`` `[`Surv`](https://rdrr.io/pkg/survival/man/Surv.html)`(``ihc_molecular_comprehensive``$``PFS_Months``,`\
`                   ``ihc_molecular_comprehensive``$``Progression_Event``)`\
`  `\
`  ``# PFS by treatment-relevant biomarker (e.g., EGFR)`\
`  ``km_pfs`` ``<-`` `[`survfit`](https://rdrr.io/pkg/survival/man/survfit.html)`(``pfs_surv`` ``~`` ``EGFR_Mutation``, data ``=`` ``ihc_molecular_comprehensive``)`\
`  `\
`  `[`cat`](https://rdrr.io/r/base/cat.html)`(``"Progression-Free Survival by EGFR Status:\n"``)`\
`  ``pfs_summary`` ``<-`` `[`summary`](https://rdrr.io/r/base/summary.html)`(``km_pfs``, times ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``6``, ``12``, ``18``, ``24``, ``30``)``)``$``table`\
`  `[`print`](https://rdrr.io/r/base/print.html)`(``pfs_summary``)`\
`  `\
`  ``# Median PFS`\
`  ``pfs_medians`` ``<-`` `[`summary`](https://rdrr.io/r/base/summary.html)`(``km_pfs``)``$``table``[``, ``"median"``]`\
`  `[`cat`](https://rdrr.io/r/base/cat.html)`(``"\nMedian PFS Times:\n"``)`\
`  `[`cat`](https://rdrr.io/r/base/cat.html)`(``"EGFR Negative:"``, ``pfs_medians``[``1``]``, ``"months\n"``)`\
`  `[`cat`](https://rdrr.io/r/base/cat.html)`(``"EGFR Positive:"``, ``pfs_medians``[``2``]``, ``"months\n"``)`\
`  `\
`  ``# Statistical test`\
`  ``logrank_pfs`` ``<-`` `[`survdiff`](https://rdrr.io/pkg/survival/man/survdiff.html)`(``pfs_surv`` ``~`` ``EGFR_Mutation``, data ``=`` ``ihc_molecular_comprehensive``)`\
`  ``p_pfs`` ``<-`` ``1`` ``-`` `[`pchisq`](https://rdrr.io/r/stats/Chisquare.html)`(``logrank_pfs``$``chisq``, ``1``)`\
`  `\
`  `[`cat`](https://rdrr.io/r/base/cat.html)`(``"\nLog-rank Test for PFS:\n"``)`\
`  `[`cat`](https://rdrr.io/r/base/cat.html)`(``"P-value:"``, `[`round`](https://rdrr.io/r/base/Round.html)`(``p_pfs``, ``4``)``, ``"\n"``)`\
`  `\
`  ``# Compare OS vs PFS findings`\
`  ``os_p`` ``<-`` ``biomarker_results``[[``"EGFR_Mutation"``]``]``$``p_value`\
`  `[`cat`](https://rdrr.io/r/base/cat.html)`(``"\nOS vs PFS Comparison:\n"``)`\
`  `[`cat`](https://rdrr.io/r/base/cat.html)`(``"Overall Survival p-value:"``, `[`round`](https://rdrr.io/r/base/Round.html)`(``os_p``, ``4``)``, ``"\n"``)`\
`  `[`cat`](https://rdrr.io/r/base/cat.html)`(``"Progression-Free Survival p-value:"``, `[`round`](https://rdrr.io/r/base/Round.html)`(``p_pfs``, ``4``)``, ``"\n"``)`\
`  `\
`  ``if``(``os_p`` ``<`` ``0.05`` ``&&`` ``p_pfs`` ``<`` ``0.05``)`` ``{`\
`    `[`cat`](https://rdrr.io/r/base/cat.html)`(``"Interpretation: EGFR status affects both OS and PFS\n"``)`\
`  ``}`` ``else`` ``if``(``p_pfs`` ``<`` ``0.05``)`` ``{`\
`    `[`cat`](https://rdrr.io/r/base/cat.html)`(``"Interpretation: EGFR status primarily affects PFS\n"``)`\
`  ``}`` ``else`` ``if``(``os_p`` ``<`` ``0.05``)`` ``{`\
`    `[`cat`](https://rdrr.io/r/base/cat.html)`(``"Interpretation: EGFR status primarily affects OS\n"``)`\
`  ``}`` ``else`` ``{`\
`    `[`cat`](https://rdrr.io/r/base/cat.html)`(``"Interpretation: EGFR status does not significantly affect survival outcomes\n"``)`\
`  ``}`\
`}`

### 5. Subgroup Analysis

Examine survival differences within specific patient subgroups.

\
`# Subgroup Survival Analysis`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"\nSubgroup Analysis: High-Grade Tumors\n"``)`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"===================================\n\n"``)`\
\
`# Focus on high-grade tumors (Grade 3)`\
`high_grade`` ``<-`` ``ihc_molecular_comprehensive``[``ihc_molecular_comprehensive``$``Grade`` ``==`` ``3``, ``]`\
\
`if``(`[`nrow`](https://rdrr.io/r/base/nrow.html)`(``high_grade``)`` ``>`` ``20``)`` ``{``  ``# Ensure adequate sample size`\
`  `[`cat`](https://rdrr.io/r/base/cat.html)`(``"High-grade tumor cohort size:"``, `[`nrow`](https://rdrr.io/r/base/nrow.html)`(``high_grade``)``, ``"patients\n"``)`\
`  `\
`  ``# Survival in high-grade tumors by EGFR status`\
`  ``surv_hg`` ``<-`` `[`Surv`](https://rdrr.io/pkg/survival/man/Surv.html)`(``high_grade``$``Overall_Survival_Months``, ``high_grade``$``Death_Event``)`\
`  ``km_hg`` ``<-`` `[`survfit`](https://rdrr.io/pkg/survival/man/survfit.html)`(``surv_hg`` ``~`` ``EGFR_Mutation``, data ``=`` ``high_grade``)`\
`  `\
`  `[`cat`](https://rdrr.io/r/base/cat.html)`(``"\nSurvival in High-Grade Tumors by EGFR Status:\n"``)`\
`  ``hg_summary`` ``<-`` `[`summary`](https://rdrr.io/r/base/summary.html)`(``km_hg``, times ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``12``, ``24``, ``36``)``)``$``table`\
`  `[`print`](https://rdrr.io/r/base/print.html)`(``hg_summary``)`\
`  `\
`  ``# Statistical test in subgroup`\
`  ``logrank_hg`` ``<-`` `[`survdiff`](https://rdrr.io/pkg/survival/man/survdiff.html)`(``surv_hg`` ``~`` ``EGFR_Mutation``, data ``=`` ``high_grade``)`\
`  ``p_hg`` ``<-`` ``1`` ``-`` `[`pchisq`](https://rdrr.io/r/stats/Chisquare.html)`(``logrank_hg``$``chisq``, ``1``)`\
`  `\
`  `[`cat`](https://rdrr.io/r/base/cat.html)`(``"Log-rank test p-value in high-grade subgroup:"``, `[`round`](https://rdrr.io/r/base/Round.html)`(``p_hg``, ``4``)``, ``"\n"``)`\
`  `\
`  ``# Compare to overall population`\
`  ``overall_p`` ``<-`` ``biomarker_results``[[``"EGFR_Mutation"``]``]``$``p_value`\
`  `[`cat`](https://rdrr.io/r/base/cat.html)`(``"\nSubgroup vs Overall Population:\n"``)`\
`  `[`cat`](https://rdrr.io/r/base/cat.html)`(``"Overall population p-value:"``, `[`round`](https://rdrr.io/r/base/Round.html)`(``overall_p``, ``4``)``, ``"\n"``)`\
`  `[`cat`](https://rdrr.io/r/base/cat.html)`(``"High-grade subgroup p-value:"``, `[`round`](https://rdrr.io/r/base/Round.html)`(``p_hg``, ``4``)``, ``"\n"``)`\
`  `\
`  ``if``(``p_hg`` ``<`` ``0.05`` ``&&`` ``overall_p`` ``>=`` ``0.05``)`` ``{`\
`    `[`cat`](https://rdrr.io/r/base/cat.html)`(``"Interpretation: EGFR effect is significant only in high-grade tumors\n"``)`\
`  ``}`` ``else`` ``if``(``p_hg`` ``>=`` ``0.05`` ``&&`` ``overall_p`` ``<`` ``0.05``)`` ``{`\
`    `[`cat`](https://rdrr.io/r/base/cat.html)`(``"Interpretation: EGFR effect is diluted in high-grade subgroup\n"``)`\
`  ``}`` ``else`` ``if``(``p_hg`` ``<`` ``overall_p``)`` ``{`\
`    `[`cat`](https://rdrr.io/r/base/cat.html)`(``"Interpretation: EGFR effect is stronger in high-grade tumors\n"``)`\
`  ``}`` ``else`` ``{`\
`    `[`cat`](https://rdrr.io/r/base/cat.html)`(``"Interpretation: EGFR effect is consistent across grades\n"``)`\
`  ``}`\
`}`` ``else`` ``{`\
`  `[`cat`](https://rdrr.io/r/base/cat.html)`(``"Insufficient sample size for subgroup analysis\n"``)`\
`}`

### 6. Risk-Based Stratification

Create risk groups and compare survival outcomes.

\
`# Risk-Based Survival Stratification`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"\nRisk-Based Survival Stratification\n"``)`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"==================================\n\n"``)`\
\
`# Create composite risk score`\
`risk_data`` ``<-`` ``ihc_molecular_comprehensive`` `[`%>%`](https://www.serdarbalci.com/jsurvival/reference/pipe.md)\
`  `[`mutate`](https://dplyr.tidyverse.org/reference/mutate.html)`(`\
`    ``# Risk factors (higher = worse prognosis)`\
`    age_risk ``=`` `[`ifelse`](https://rdrr.io/r/base/ifelse.html)`(``Age`` ``>`` ``65``, ``1``, ``0``)``,`\
`    grade_risk ``=`` `[`ifelse`](https://rdrr.io/r/base/ifelse.html)`(``Grade`` ``==`` ``3``, ``1``, ``0``)``,`\
`    egfr_risk ``=`` `[`ifelse`](https://rdrr.io/r/base/ifelse.html)`(``EGFR_Mutation`` ``==`` ``"Positive"``, ``1``, ``0``)``,`\
`    `\
`    ``# Protective factors (higher = better prognosis)`\
`    msi_protective ``=`` `[`ifelse`](https://rdrr.io/r/base/ifelse.html)`(``MSI_Status`` ``==`` ``"MSI-High"``, ``1``, ``0``)``,`\
`    `\
`    ``# Composite risk score (0-3, higher = worse)`\
`    risk_score ``=`` ``age_risk`` ``+`` ``grade_risk`` ``+`` ``egfr_risk`` ``-`` ``msi_protective`\
`  ``)`` `[`%>%`](https://www.serdarbalci.com/jsurvival/reference/pipe.md)\
`  `[`mutate`](https://dplyr.tidyverse.org/reference/mutate.html)`(`\
`    ``# Risk groups`\
`    risk_group ``=`` `[`case_when`](https://dplyr.tidyverse.org/reference/case-and-replace-when.html)`(`\
`      ``risk_score`` ``<=`` ``0`` ``~`` ``"Low Risk"``,`\
`      ``risk_score`` ``==`` ``1`` ``~`` ``"Intermediate Risk"``, `\
`      ``risk_score`` ``>=`` ``2`` ``~`` ``"High Risk"`\
`    ``)``,`\
`    risk_group ``=`` `[`factor`](https://rdrr.io/r/base/factor.html)`(``risk_group``, levels ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``"Low Risk"``, ``"Intermediate Risk"``, ``"High Risk"``)``)`\
`  ``)`\
\
`# Risk group distribution`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"Risk Group Distribution:\n"``)`\
`risk_dist`` ``<-`` `[`table`](https://rdrr.io/r/base/table.html)`(``risk_data``$``risk_group``)`\
[`print`](https://rdrr.io/r/base/print.html)`(``risk_dist``)`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"Percentages:"``, `[`round`](https://rdrr.io/r/base/Round.html)`(`[`prop.table`](https://rdrr.io/r/base/proportions.html)`(``risk_dist``)`` ``*`` ``100``, ``1``)``, ``"%\n"``)`\
\
`# Survival by risk group`\
`if``(`[`requireNamespace`](https://rdrr.io/r/base/ns-load.html)`(``"survival"``, quietly ``=`` ``TRUE``)``)`` ``{`\
`  ``surv_risk`` ``<-`` `[`Surv`](https://rdrr.io/pkg/survival/man/Surv.html)`(``risk_data``$``Overall_Survival_Months``, ``risk_data``$``Death_Event``)`\
`  ``km_risk`` ``<-`` `[`survfit`](https://rdrr.io/pkg/survival/man/survfit.html)`(``surv_risk`` ``~`` ``risk_group``, data ``=`` ``risk_data``)`\
`  `\
`  `[`cat`](https://rdrr.io/r/base/cat.html)`(``"\nSurvival by Risk Group:\n"``)`\
`  ``risk_summary`` ``<-`` `[`summary`](https://rdrr.io/r/base/summary.html)`(``km_risk``, times ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``12``, ``24``, ``36``, ``48``)``)``$``table`\
`  `[`print`](https://rdrr.io/r/base/print.html)`(``risk_summary``)`\
`  `\
`  ``# Risk group medians`\
`  ``risk_medians`` ``<-`` `[`summary`](https://rdrr.io/r/base/summary.html)`(``km_risk``)``$``table``[``, ``"median"``]`\
`  `[`cat`](https://rdrr.io/r/base/cat.html)`(``"\nMedian Survival by Risk Group:\n"``)`\
`  ``for``(``i`` ``in`` ``1``:`[`length`](https://rdrr.io/r/base/length.html)`(``risk_medians``)``)`` ``{`\
`    `[`cat`](https://rdrr.io/r/base/cat.html)`(`[`levels`](https://rdrr.io/r/base/levels.html)`(``risk_data``$``risk_group``)``[``i``]``, ``":"``, ``risk_medians``[``i``]``, ``"months\n"``)`\
`  ``}`\
`  `\
`  ``# Statistical test for risk stratification`\
`  ``logrank_risk`` ``<-`` `[`survdiff`](https://rdrr.io/pkg/survival/man/survdiff.html)`(``surv_risk`` ``~`` ``risk_group``, data ``=`` ``risk_data``)`\
`  ``chi_sq_risk`` ``<-`` ``logrank_risk``$``chisq`\
`  ``df_risk`` ``<-`` `[`length`](https://rdrr.io/r/base/length.html)`(`[`levels`](https://rdrr.io/r/base/levels.html)`(``risk_data``$``risk_group``)``)`` ``-`` ``1`\
`  ``p_risk`` ``<-`` ``1`` ``-`` `[`pchisq`](https://rdrr.io/r/stats/Chisquare.html)`(``chi_sq_risk``, ``df_risk``)`\
`  `\
`  `[`cat`](https://rdrr.io/r/base/cat.html)`(``"\nRisk Stratification Test:\n"``)`\
`  `[`cat`](https://rdrr.io/r/base/cat.html)`(``"Chi-square:"``, `[`round`](https://rdrr.io/r/base/Round.html)`(``chi_sq_risk``, ``3``)``, ``"\n"``)`\
`  `[`cat`](https://rdrr.io/r/base/cat.html)`(``"P-value:"``, `[`round`](https://rdrr.io/r/base/Round.html)`(``p_risk``, ``4``)``, ``"\n"``)`\
`  `\
`  ``# Trend test`\
`  ``risk_numeric`` ``<-`` `[`as.numeric`](https://rdrr.io/r/base/numeric.html)`(``risk_data``$``risk_group``)`\
`  ``cox_trend`` ``<-`` `[`coxph`](https://rdrr.io/pkg/survival/man/coxph.html)`(``surv_risk`` ``~`` ``risk_numeric``, data ``=`` ``risk_data``)`\
`  ``trend_p`` ``<-`` `[`summary`](https://rdrr.io/r/base/summary.html)`(``cox_trend``)``$``coefficients``[``, ``"Pr(>|z|)"``]`\
`  ``hr_trend`` ``<-`` `[`exp`](https://rdrr.io/r/base/Log.html)`(``cox_trend``$``coefficients``)`\
`  `\
`  `[`cat`](https://rdrr.io/r/base/cat.html)`(``"\nTrend Analysis:\n"``)`\
`  `[`cat`](https://rdrr.io/r/base/cat.html)`(``"Hazard ratio per risk level:"``, `[`round`](https://rdrr.io/r/base/Round.html)`(``hr_trend``, ``2``)``, ``"\n"``)`\
`  `[`cat`](https://rdrr.io/r/base/cat.html)`(``"Trend test p-value:"``, `[`round`](https://rdrr.io/r/base/Round.html)`(``trend_p``, ``4``)``, ``"\n"``)`\
`  `\
`  ``# Model performance`\
`  ``c_index`` ``<-`` `[`summary`](https://rdrr.io/r/base/summary.html)`(``cox_trend``)``$``concordance``[``1``]`\
`  `[`cat`](https://rdrr.io/r/base/cat.html)`(``"Concordance index:"``, `[`round`](https://rdrr.io/r/base/Round.html)`(``c_index``, ``3``)``, ``"\n"``)`\
`  `\
`  ``if``(``c_index`` ``>=`` ``0.7``)`` ``{`\
`    `[`cat`](https://rdrr.io/r/base/cat.html)`(``"Risk model performance: Excellent (C-index >= 0.7)\n"``)`\
`  ``}`` ``else`` ``if``(``c_index`` ``>=`` ``0.6``)`` ``{`\
`    `[`cat`](https://rdrr.io/r/base/cat.html)`(``"Risk model performance: Good (C-index 0.6-0.7)\n"``)`\
`  ``}`` ``else`` ``{`\
`    `[`cat`](https://rdrr.io/r/base/cat.html)`(``"Risk model performance: Poor (C-index < 0.6)\n"``)`\
`  ``}`\
`}`

## Statistical Considerations

### Power and Sample Size

Important considerations for survival comparisons.

\
`# Sample Size and Power Considerations`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"Sample Size and Power Analysis\n"``)`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"==============================\n\n"``)`\
\
`# Current study characteristics`\
`total_n`` ``<-`` `[`nrow`](https://rdrr.io/r/base/nrow.html)`(``ihc_molecular_comprehensive``)`\
`events`` ``<-`` `[`sum`](https://rdrr.io/r/base/sum.html)`(``ihc_molecular_comprehensive``$``Death_Event``)`\
`event_rate`` ``<-`` `[`mean`](https://rdrr.io/r/base/mean.html)`(``ihc_molecular_comprehensive``$``Death_Event``)`\
\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"Current Study Characteristics:\n"``)`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"Total sample size:"``, ``total_n``, ``"\n"``)`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"Total events:"``, ``events``, ``"\n"``)`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"Overall event rate:"``, `[`round`](https://rdrr.io/r/base/Round.html)`(``event_rate`` ``*`` ``100``, ``1``)``, ``"%\n"``)`\
\
`# Group sizes for major comparisons`\
`egfr_groups`` ``<-`` `[`table`](https://rdrr.io/r/base/table.html)`(``ihc_molecular_comprehensive``$``EGFR_Mutation``)`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"\nEGFR Group Sizes:\n"``)`\
[`print`](https://rdrr.io/r/base/print.html)`(``egfr_groups``)`\
\
`# Events per group`\
`egfr_events`` ``<-`` ``ihc_molecular_comprehensive`` `[`%>%`](https://www.serdarbalci.com/jsurvival/reference/pipe.md)\
`  `[`group_by`](https://dplyr.tidyverse.org/reference/group_by.html)`(``EGFR_Mutation``)`` `[`%>%`](https://www.serdarbalci.com/jsurvival/reference/pipe.md)\
`  `[`summarise`](https://dplyr.tidyverse.org/reference/summarise.html)`(`\
`    n ``=`` `[`n`](https://dplyr.tidyverse.org/reference/context.html)`(``)``,`\
`    events ``=`` `[`sum`](https://rdrr.io/r/base/sum.html)`(``Death_Event``)``,`\
`    event_rate ``=`` `[`round`](https://rdrr.io/r/base/Round.html)`(`[`mean`](https://rdrr.io/r/base/mean.html)`(``Death_Event``)`` ``*`` ``100``, ``1``)``,`\
`    .groups ``=`` ``'drop'`\
`  ``)`\
\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"\nEvents by EGFR Status:\n"``)`\
[`print`](https://rdrr.io/r/base/print.html)`(``egfr_events``)`\
\
`# Power estimation guidelines`\
`min_events_per_group`` ``<-`` ``10`\
`adequate_events`` ``<-`` `[`all`](https://rdrr.io/r/base/all.html)`(``egfr_events``$``events`` ``>=`` ``min_events_per_group``)`\
\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"\nPower Assessment:\n"``)`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"Minimum events per group recommended:"``, ``min_events_per_group``, ``"\n"``)`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"Adequate events per group:"``, ``adequate_events``, ``"\n"``)`\
\
`if``(``adequate_events``)`` ``{`\
`  `[`cat`](https://rdrr.io/r/base/cat.html)`(``"Conclusion: Adequate power for primary comparisons\n"``)`\
`}`` ``else`` ``{`\
`  `[`cat`](https://rdrr.io/r/base/cat.html)`(``"Conclusion: Limited power - consider pooling groups or longer follow-up\n"``)`\
`}`\
\
`# Effect size detectability`\
`median_diff_detectable`` ``<-`` `[`sqrt`](https://rdrr.io/r/base/MathFun.html)`(``4`` ``/`` `[`min`](https://rdrr.io/r/base/Extremes.html)`(``egfr_events``$``events``)``)`` ``*`` ``12``  ``# Rough approximation`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"Approximately detectable median survival difference:"``, `[`round`](https://rdrr.io/r/base/Round.html)`(``median_diff_detectable``, ``1``)``, ``"months\n"``)`

### Multiple Comparisons

Addressing multiple testing in survival comparisons.

\
`# Multiple Comparisons Adjustment`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"\nMultiple Comparisons Consideration\n"``)`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"=================================\n\n"``)`\
\
`# Collect all p-values from biomarker analyses`\
`all_p_values`` ``<-`` `[`sapply`](https://rdrr.io/r/base/lapply.html)`(``biomarker_results``, ``function``(``x``)`` ``x``$``p_value``)`\
`all_p_values`` ``<-`` ``all_p_values``[``!`[`is.na`](https://rdrr.io/r/base/NA.html)`(``all_p_values``)``]`\
\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"Raw P-values from Biomarker Analyses:\n"``)`\
`for``(``i`` ``in`` ``1``:`[`length`](https://rdrr.io/r/base/length.html)`(``all_p_values``)``)`` ``{`\
`  `[`cat`](https://rdrr.io/r/base/cat.html)`(`[`names`](https://rdrr.io/r/base/names.html)`(``all_p_values``)``[``i``]``, ``":"``, `[`round`](https://rdrr.io/r/base/Round.html)`(``all_p_values``[``i``]``, ``4``)``, ``"\n"``)`\
`}`\
\
`# Bonferroni correction`\
`bonferroni_alpha`` ``<-`` ``0.05`` ``/`` `[`length`](https://rdrr.io/r/base/length.html)`(``all_p_values``)`\
`bonferroni_significant`` ``<-`` ``all_p_values`` ``<`` ``bonferroni_alpha`\
\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"\nBonferroni Correction:\n"``)`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"Adjusted alpha level:"``, `[`round`](https://rdrr.io/r/base/Round.html)`(``bonferroni_alpha``, ``4``)``, ``"\n"``)`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"Significant after Bonferroni correction:\n"``)`\
`if``(`[`any`](https://rdrr.io/r/base/any.html)`(``bonferroni_significant``)``)`` ``{`\
`  ``for``(``i`` ``in`` `[`which`](https://rdrr.io/r/base/which.html)`(``bonferroni_significant``)``)`` ``{`\
`    `[`cat`](https://rdrr.io/r/base/cat.html)`(`[`names`](https://rdrr.io/r/base/names.html)`(``all_p_values``)``[``i``]``, ``": p ="``, `[`round`](https://rdrr.io/r/base/Round.html)`(``all_p_values``[``i``]``, ``4``)``, ``"< α ="``, `[`round`](https://rdrr.io/r/base/Round.html)`(``bonferroni_alpha``, ``4``)``, ``"\n"``)`\
`  ``}`\
`}`` ``else`` ``{`\
`  `[`cat`](https://rdrr.io/r/base/cat.html)`(``"None remain significant after correction\n"``)`\
`}`\
\
`# False Discovery Rate (FDR) control`\
`if``(`[`requireNamespace`](https://rdrr.io/r/base/ns-load.html)`(``"stats"``, quietly ``=`` ``TRUE``)``)`` ``{`\
`  ``fdr_adjusted`` ``<-`` `[`p.adjust`](https://rdrr.io/r/stats/p.adjust.html)`(``all_p_values``, method ``=`` ``"fdr"``)`\
`  ``fdr_significant`` ``<-`` ``fdr_adjusted`` ``<`` ``0.05`\
`  `\
`  `[`cat`](https://rdrr.io/r/base/cat.html)`(``"\nFalse Discovery Rate (FDR) Adjustment:\n"``)`\
`  ``for``(``i`` ``in`` ``1``:`[`length`](https://rdrr.io/r/base/length.html)`(``all_p_values``)``)`` ``{`\
`    `[`cat`](https://rdrr.io/r/base/cat.html)`(`[`names`](https://rdrr.io/r/base/names.html)`(``all_p_values``)``[``i``]``, ``": raw p ="``, `[`round`](https://rdrr.io/r/base/Round.html)`(``all_p_values``[``i``]``, ``4``)``, `\
`        ``", FDR p ="``, `[`round`](https://rdrr.io/r/base/Round.html)`(``fdr_adjusted``[``i``]``, ``4``)``, ``"\n"``)`\
`  ``}`\
`  `\
`  `[`cat`](https://rdrr.io/r/base/cat.html)`(``"\nSignificant after FDR correction:\n"``)`\
`  ``if``(`[`any`](https://rdrr.io/r/base/any.html)`(``fdr_significant``)``)`` ``{`\
`    ``for``(``i`` ``in`` `[`which`](https://rdrr.io/r/base/which.html)`(``fdr_significant``)``)`` ``{`\
`      `[`cat`](https://rdrr.io/r/base/cat.html)`(`[`names`](https://rdrr.io/r/base/names.html)`(``all_p_values``)``[``i``]``, ``": FDR p ="``, `[`round`](https://rdrr.io/r/base/Round.html)`(``fdr_adjusted``[``i``]``, ``4``)``, ``"< 0.05\n"``)`\
`    ``}`\
`  ``}`` ``else`` ``{`\
`    `[`cat`](https://rdrr.io/r/base/cat.html)`(``"None remain significant after FDR correction\n"``)`\
`  ``}`\
`}`\
\
`# Recommendation`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"\nRecommendation:\n"``)`\
`if``(`[`length`](https://rdrr.io/r/base/length.html)`(``all_p_values``)`` ``<=`` ``3``)`` ``{`\
`  `[`cat`](https://rdrr.io/r/base/cat.html)`(``"With"``, `[`length`](https://rdrr.io/r/base/length.html)`(``all_p_values``)``, ``"comparisons, multiple testing adjustment may not be necessary\n"``)`\
`}`` ``else`` ``if``(`[`any`](https://rdrr.io/r/base/any.html)`(``fdr_significant``)``)`` ``{`\
`  `[`cat`](https://rdrr.io/r/base/cat.html)`(``"Use FDR-adjusted p-values for interpretation\n"``)`\
`}`` ``else`` ``if``(`[`any`](https://rdrr.io/r/base/any.html)`(``bonferroni_significant``)``)`` ``{`\
`  `[`cat`](https://rdrr.io/r/base/cat.html)`(``"Conservative Bonferroni correction identifies significant findings\n"``)`\
`}`` ``else`` ``{`\
`  `[`cat`](https://rdrr.io/r/base/cat.html)`(``"Consider exploratory interpretation due to multiple testing\n"``)`\
`}`

## Best Practices and Interpretation

### Clinical Significance

Guidelines for interpreting survival differences.

\
`# Clinical Significance Assessment`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"Clinical Significance Guidelines\n"``)`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"===============================\n\n"``)`\
\
`# Establish clinical significance thresholds`\
`clinically_meaningful_months`` ``<-`` ``6``  ``# Minimum meaningful difference`\
`highly_meaningful_months`` ``<-`` ``12``     ``# Highly meaningful difference`\
\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"Clinical Significance Thresholds:\n"``)`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"Meaningful difference: >="``, ``clinically_meaningful_months``, ``"months\n"``)`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"Highly meaningful difference: >="``, ``highly_meaningful_months``, ``"months\n\n"``)`\
\
`# Assess each comparison`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"Clinical Significance Assessment:\n"``)`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"=================================\n"``)`\
\
`# EGFR comparison example`\
`if``(``"EGFR_Mutation"`` `[`%in%`](https://rdrr.io/r/base/match.html)` `[`names`](https://rdrr.io/r/base/names.html)`(``biomarker_results``)`` ``&&`` ``biomarker_results``[[``"EGFR_Mutation"``]``]``$``significant``)`` ``{`\
`  ``egfr_medians`` ``<-`` `[`summary`](https://rdrr.io/r/base/summary.html)`(`[`survfit`](https://rdrr.io/pkg/survival/man/survfit.html)`(`[`Surv`](https://rdrr.io/pkg/survival/man/Surv.html)`(``Overall_Survival_Months``, ``Death_Event``)`` ``~`` ``EGFR_Mutation``, `\
`                                 data ``=`` ``ihc_molecular_comprehensive``)``)``$``table``[``, ``"median"``]`\
`  ``egfr_diff`` ``<-`` `[`abs`](https://rdrr.io/r/base/MathFun.html)`(`[`diff`](https://rdrr.io/r/base/diff.html)`(``egfr_medians``)``)`\
`  `\
`  `[`cat`](https://rdrr.io/r/base/cat.html)`(``"EGFR Mutation Status:\n"``)`\
`  `[`cat`](https://rdrr.io/r/base/cat.html)`(``"Median survival difference:"``, `[`round`](https://rdrr.io/r/base/Round.html)`(``egfr_diff``, ``1``)``, ``"months\n"``)`\
`  `[`cat`](https://rdrr.io/r/base/cat.html)`(``"Statistical significance: Yes (p < 0.05)\n"``)`\
`  `\
`  ``if``(``egfr_diff`` ``>=`` ``highly_meaningful_months``)`` ``{`\
`    `[`cat`](https://rdrr.io/r/base/cat.html)`(``"Clinical significance: Highly meaningful (>=12 months)\n"``)`\
`  ``}`` ``else`` ``if``(``egfr_diff`` ``>=`` ``clinically_meaningful_months``)`` ``{`\
`    `[`cat`](https://rdrr.io/r/base/cat.html)`(``"Clinical significance: Meaningful (6-12 months)\n"``)`\
`  ``}`` ``else`` ``{`\
`    `[`cat`](https://rdrr.io/r/base/cat.html)`(``"Clinical significance: Limited (<6 months)\n"``)`\
`  ``}`\
`  `\
`  ``# Additional considerations`\
`  `[`cat`](https://rdrr.io/r/base/cat.html)`(``"Additional considerations:\n"``)`\
`  ``if``(``egfr_diff`` ``>=`` ``clinically_meaningful_months``)`` ``{`\
`    `[`cat`](https://rdrr.io/r/base/cat.html)`(``"- Difference likely to be noticeable to patients and families\n"``)`\
`    `[`cat`](https://rdrr.io/r/base/cat.html)`(``"- May influence treatment decisions\n"``)`\
`    `[`cat`](https://rdrr.io/r/base/cat.html)`(``"- Consider for biomarker-guided therapy\n"``)`\
`  ``}`` ``else`` ``{`\
`    `[`cat`](https://rdrr.io/r/base/cat.html)`(``"- Difference may be too small to be clinically relevant\n"``)`\
`    `[`cat`](https://rdrr.io/r/base/cat.html)`(``"- Statistical significance may not translate to clinical utility\n"``)`\
`    `[`cat`](https://rdrr.io/r/base/cat.html)`(``"- Consider as prognostic information only\n"``)`\
`  ``}`\
`}`\
\
`# General interpretation framework`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"\nGeneral Interpretation Framework:\n"``)`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"- Statistical significance indicates reliable difference\n"``)`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"- Clinical significance requires meaningful survival benefit\n"``)`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"- Consider both statistical and clinical significance together\n"``)`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"- Account for confidence intervals and uncertainty\n"``)`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"- Evaluate biological plausibility of findings\n"``)`

### Reporting Guidelines

Comprehensive reporting of survival comparisons.

\
`# Reporting Guidelines for Survival Comparisons`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"Reporting Guidelines\n"``)`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"===================\n\n"``)`\
\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"Essential Elements to Report:\n"``)`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"1. Study Population:\n"``)`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"   - Total sample size:"``, `[`nrow`](https://rdrr.io/r/base/nrow.html)`(``ihc_molecular_comprehensive``)``, ``"\n"``)`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"   - Follow-up characteristics\n"``)`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"   - Censoring pattern\n\n"``)`\
\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"2. Descriptive Statistics:\n"``)`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"   - Group sizes and event rates\n"``)`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"   - Median follow-up time\n"``)`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"   - Median survival times with confidence intervals\n\n"``)`\
\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"3. Statistical Tests:\n"``)`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"   - Log-rank test statistics and p-values\n"``)`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"   - Hazard ratios with 95% confidence intervals\n"``)`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"   - Multiple comparison adjustments (if applicable)\n\n"``)`\
\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"4. Visualization:\n"``)`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"   - Kaplan-Meier survival curves\n"``)`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"   - Number at risk tables\n"``)`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"   - Confidence bands (optional)\n\n"``)`\
\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"5. Clinical Interpretation:\n"``)`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"   - Clinical significance assessment\n"``)`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"   - Biological plausibility\n"``)`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"   - Limitations and potential biases\n\n"``)`\
\
`# Example results summary`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"Example Results Summary:\n"``)`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"========================\n"``)`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"Among"``, `[`nrow`](https://rdrr.io/r/base/nrow.html)`(``ihc_molecular_comprehensive``)``, ``"patients with comprehensive molecular profiling,"``)`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"survival comparisons were performed for key biomarkers.\n"``)`\
\
`significant_findings`` ``<-`` `[`sum`](https://rdrr.io/r/base/sum.html)`(`[`sapply`](https://rdrr.io/r/base/lapply.html)`(``biomarker_results``, ``function``(``x``)`` ``x``$``significant``)``)`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"Of"``, `[`length`](https://rdrr.io/r/base/length.html)`(``biomarker_results``)``, ``"biomarkers evaluated,"``, ``significant_findings``, `\
`    ``"showed statistically significant survival differences.\n"``)`\
\
`if``(``significant_findings`` ``>`` ``0``)`` ``{`\
`  `[`cat`](https://rdrr.io/r/base/cat.html)`(``"These findings suggest potential prognostic value for molecular stratification"``)`\
`  `[`cat`](https://rdrr.io/r/base/cat.html)`(``"in this patient population.\n"``)`\
`}`` ``else`` ``{`\
`  `[`cat`](https://rdrr.io/r/base/cat.html)`(``"No significant prognostic biomarkers were identified in this analysis.\n"``)`\
`}`

## Integration with jamovi

### Using comparingsurvival in jamovi

Step-by-step guide for jamovi users.

\
`# jamovi Integration Guide`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"Using comparingsurvival in jamovi\n"``)`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"=================================\n\n"``)`\
\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"Step-by-Step Instructions:\n"``)`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"1. Data Preparation:\n"``)`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"   - Ensure survival time variable (continuous)\n"``)`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"   - Event indicator variable (0/1 or logical)\n"``)`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"   - Grouping variable (categorical)\n\n"``)`\
\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"2. Access the Function:\n"``)`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"   - Navigate to: jSurvival → Comparing Survival\n"``)`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"   - Or use: Analyses → ClinicoPath → jSurvival → Comparing Survival\n\n"``)`\
\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"3. Variable Assignment:\n"``)`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"   - Time Variable: Select survival time column\n"``)`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"   - Event Variable: Select event indicator\n"``)`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"   - Groups: Select grouping variable\n\n"``)`\
\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"4. Output Options:\n"``)`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"   - Survival curves: Check for Kaplan-Meier plots\n"``)`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"   - Statistics: Check for detailed statistical output\n"``)`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"   - Risk tables: Check for number at risk tables\n\n"``)`\
\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"5. Interpretation:\n"``)`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"   - Review log-rank test p-value\n"``)`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"   - Examine survival curves visually\n"``)`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"   - Check median survival differences\n"``)`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"   - Consider clinical significance\n\n"``)`\
\
`# Common variable formats`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"Common Variable Formats:\n"``)`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"- Time: months, days, years (numeric)\n"``)`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"- Event: 1=event, 0=censored (or TRUE/FALSE)\n"``)`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"- Groups: factor levels (e.g., 'Control', 'Treatment')\n\n"``)`\
\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"Troubleshooting:\n"``)`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"- Ensure no missing values in key variables\n"``)`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"- Check that event rates are reasonable (>5% per group)\n"``)`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"- Verify adequate sample sizes per group\n"``)`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"- Confirm proper variable types\n"``)`

## Conclusion

The **comparingsurvival** function provides comprehensive tools for
group-wise survival comparisons, from basic two-group analyses to
complex multi-biomarker evaluations. Proper application requires
attention to both statistical methodology and clinical interpretation.

### Key Takeaways

1.  **Statistical Rigor**: Use appropriate methods (Kaplan-Meier,
    log-rank tests)
2.  **Clinical Relevance**: Consider both statistical and clinical
    significance
3.  **Multiple Comparisons**: Adjust for multiple testing when
    appropriate
4.  **Sample Size**: Ensure adequate power for meaningful comparisons
5.  **Interpretation**: Balance statistical findings with biological
    plausibility

### Next Steps

- Explore advanced survival modeling with Cox regression
- Consider competing risks analysis for complex outcomes
- Integrate findings with other ClinicoPath modules
- Develop prognostic models based on significant biomarkers

------------------------------------------------------------------------

*This vignette demonstrates comprehensive survival comparison
methodology using the comparingsurvival function. Apply these principles
to your own clinical datasets for robust survival analysis.*
