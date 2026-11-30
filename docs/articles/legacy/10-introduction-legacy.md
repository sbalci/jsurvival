# jsurvival: Introduction to Survival Analysis for Clinical Research

## Introduction

jsurvival provides comprehensive survival analysis tools specifically
designed for clinical research and oncology studies. This module offers
user-friendly interfaces for time-to-event analysis, from basic
Kaplan-Meier curves to advanced competing risks and multivariate Cox
regression models.

**Learning Objectives:**

- Master fundamental survival analysis concepts and methods
- Learn Kaplan-Meier survival curve construction and interpretation
- Apply Cox proportional hazards regression for multivariable analysis
- Understand competing risks analysis for complex clinical scenarios
- Implement molecular biomarker survival analysis workflows
- Create publication-ready survival plots and tables

### Module Overview

jsurvival encompasses four main areas of survival analysis:

#### 1. **Basic Survival Analysis**

- **Kaplan-Meier Curves**: Non-parametric survival estimation
- **Log-rank Tests**: Compare survival between groups
- **Median Survival**: Time-to-event summary statistics
- **Confidence Intervals**: Uncertainty quantification for survival
  estimates

#### 2. **Regression Models**

- **Cox Proportional Hazards**: Multivariable time-to-event modeling
- **Stratified Cox Models**: Account for non-proportional hazards
- **Time-dependent Covariates**: Dynamic risk factor modeling
- **Model Diagnostics**: Assumption testing and validation

#### 3. **Advanced Methods**

- **Competing Risks**: Multiple event types analysis
- **Multistate Models**: Disease progression modeling
- **Parametric Survival**: Weibull, exponential, and other distributions
- **Frailty Models**: Unobserved heterogeneity modeling

#### 4. **Clinical Applications**

- **Biomarker Analysis**: Molecular predictor evaluation
- **Treatment Comparisons**: Therapeutic intervention assessment
- **Prognostic Models**: Risk stratification tools
- **Real-World Evidence**: Population-based survival studies

\
[`library`](https://rdrr.io/r/base/library.html)`(``ClinicoPath``)`\
[`library`](https://rdrr.io/r/base/library.html)`(`[`survival`](https://github.com/therneau/survival)`)`\
[`library`](https://rdrr.io/r/base/library.html)`(`[`dplyr`](https://dplyr.tidyverse.org)`)`

## Getting Started

### Sample Data Overview

\
`# Load molecular pathology survival data`\
[`data`](https://rdrr.io/r/utils/data.html)`(``ihc_molecular_comprehensive``)`\
\
`# Survival data structure`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"Survival dataset dimensions:"``, `[`nrow`](https://rdrr.io/r/base/nrow.html)`(``ihc_molecular_comprehensive``)``, ``"×"``, `[`ncol`](https://rdrr.io/r/base/nrow.html)`(``ihc_molecular_comprehensive``)``, ``"\n"``)`\
\
`# Key survival variables`\
`survival_vars`` ``<-`` `[`c`](https://rdrr.io/r/base/c.html)`(``"Overall_Survival_Months"``, ``"Death_Event"``, ``"PFS_Months"``, ``"Progression_Event"``)`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"Survival variables:"``, `[`paste`](https://rdrr.io/r/base/paste.html)`(``survival_vars``, collapse ``=`` ``", "``)``, ``"\n"``)`\
\
`# Molecular biomarkers for stratification`\
`biomarker_vars`` ``<-`` `[`c`](https://rdrr.io/r/base/c.html)`(``"EGFR_Mutation"``, ``"MSI_Status"``, ``"HER2_IHC"``, ``"PD_L1_TPS"``)`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"Biomarker variables:"``, `[`paste`](https://rdrr.io/r/base/paste.html)`(``biomarker_vars``, collapse ``=`` ``", "``)``, ``"\n"``)`\
\
`# Basic survival summary`\
`survival_summary`` ``<-`` ``ihc_molecular_comprehensive`` `[`%>%`](https://www.serdarbalci.com/jsurvival/reference/pipe.md)\
`  `[`summarise`](https://dplyr.tidyverse.org/reference/summarise.html)`(`\
`    n ``=`` `[`n`](https://dplyr.tidyverse.org/reference/context.html)`(``)``,`\
`    median_os ``=`` `[`median`](https://rdrr.io/r/stats/median.html)`(``Overall_Survival_Months``)``,`\
`    death_rate ``=`` `[`round`](https://rdrr.io/r/base/Round.html)`(`[`mean`](https://rdrr.io/r/base/mean.html)`(``Death_Event``)`` ``*`` ``100``, ``1``)``,`\
`    median_pfs ``=`` `[`median`](https://rdrr.io/r/stats/median.html)`(``PFS_Months``)``,`\
`    progression_rate ``=`` `[`round`](https://rdrr.io/r/base/Round.html)`(`[`mean`](https://rdrr.io/r/base/mean.html)`(``Progression_Event``)`` ``*`` ``100``, ``1``)`\
`  ``)`\
\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"\nSurvival Summary:\n"``)`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"Patients:"``, ``survival_summary``$``n``, ``"\n"``)`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"Median OS:"``, ``survival_summary``$``median_os``, ``"months\n"``)`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"Death rate:"``, ``survival_summary``$``death_rate``, ``"%\n"``)`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"Median PFS:"``, ``survival_summary``$``median_pfs``, ``"months\n"``)`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"Progression rate:"``, ``survival_summary``$``progression_rate``, ``"%\n"``)`

## Core Survival Analysis

### 1. Kaplan-Meier Survival Analysis

Foundation of survival analysis for time-to-event data.

\
`# Kaplan-Meier Analysis Example`\
`# In jamovi: jsurvival > Survival Analysis`\
\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"Kaplan-Meier Survival Analysis\n"``)`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"==============================\n\n"``)`\
\
`if``(`[`requireNamespace`](https://rdrr.io/r/base/ns-load.html)`(``"survival"``, quietly ``=`` ``TRUE``)``)`` ``{`\
`  `[`library`](https://rdrr.io/r/base/library.html)`(`[`survival`](https://github.com/therneau/survival)`)`\
`  `\
`  ``# Create survival object`\
`  ``surv_obj`` ``<-`` `[`Surv`](https://rdrr.io/pkg/survival/man/Surv.html)`(``ihc_molecular_comprehensive``$``Overall_Survival_Months``,`\
`                   ``ihc_molecular_comprehensive``$``Death_Event``)`\
`  `\
`  ``# Overall survival curve`\
`  ``km_overall`` ``<-`` `[`survfit`](https://rdrr.io/pkg/survival/man/survfit.html)`(``surv_obj`` ``~`` ``1``, data ``=`` ``ihc_molecular_comprehensive``)`\
`  `\
`  `[`cat`](https://rdrr.io/r/base/cat.html)`(``"Overall Survival Analysis:\n"``)`\
`  `[`print`](https://rdrr.io/r/base/print.html)`(`[`summary`](https://rdrr.io/r/base/summary.html)`(``km_overall``, times ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``12``, ``24``, ``36``, ``60``)``)``$``table``)`\
`  `\
`  ``# Survival by EGFR mutation status`\
`  ``km_egfr`` ``<-`` `[`survfit`](https://rdrr.io/pkg/survival/man/survfit.html)`(``surv_obj`` ``~`` ``EGFR_Mutation``, data ``=`` ``ihc_molecular_comprehensive``)`\
`  `\
`  `[`cat`](https://rdrr.io/r/base/cat.html)`(``"\nSurvival by EGFR Status:\n"``)`\
`  ``egfr_summary`` ``<-`` `[`summary`](https://rdrr.io/r/base/summary.html)`(``km_egfr``)``$``table`\
`  `[`print`](https://rdrr.io/r/base/print.html)`(``egfr_summary``)`\
`  `\
`  ``# Log-rank test`\
`  ``logrank_egfr`` ``<-`` `[`survdiff`](https://rdrr.io/pkg/survival/man/survdiff.html)`(``surv_obj`` ``~`` ``EGFR_Mutation``, data ``=`` ``ihc_molecular_comprehensive``)`\
`  ``p_value`` ``<-`` ``1`` ``-`` `[`pchisq`](https://rdrr.io/r/stats/Chisquare.html)`(``logrank_egfr``$``chisq``, ``1``)`\
`  `\
`  `[`cat`](https://rdrr.io/r/base/cat.html)`(``"\nLog-rank test p-value:"``, `[`round`](https://rdrr.io/r/base/Round.html)`(``p_value``, ``4``)``, ``"\n"``)`\
`  `\
`  ``if``(``p_value`` ``<`` ``0.05``)`` ``{`\
`    `[`cat`](https://rdrr.io/r/base/cat.html)`(``"Conclusion: Significant difference in survival by EGFR status\n"``)`\
`  ``}`` ``else`` ``{`\
`    `[`cat`](https://rdrr.io/r/base/cat.html)`(``"Conclusion: No significant difference in survival by EGFR status\n"``)`\
`  ``}`\
`}`

### 2. Cox Proportional Hazards Regression

Multivariable analysis accounting for multiple prognostic factors.

\
`# Cox Regression Analysis Example`\
`# In jamovi: jsurvival > Cox Diagnostics`\
\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"\nCox Proportional Hazards Regression\n"``)`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"===================================\n\n"``)`\
\
`if``(`[`requireNamespace`](https://rdrr.io/r/base/ns-load.html)`(``"survival"``, quietly ``=`` ``TRUE``)``)`` ``{`\
`  ``# Multivariable Cox model`\
`  ``cox_model`` ``<-`` `[`coxph`](https://rdrr.io/pkg/survival/man/coxph.html)`(`[`Surv`](https://rdrr.io/pkg/survival/man/Surv.html)`(``Overall_Survival_Months``, ``Death_Event``)`` ``~`` `\
`                     ``EGFR_Mutation`` ``+`` ``MSI_Status`` ``+`` ``Age`` ``+`` ``Grade`` ``+`` ``Tumor_Mutational_Burden``,`\
`                     data ``=`` ``ihc_molecular_comprehensive``)`\
`  `\
`  `[`cat`](https://rdrr.io/r/base/cat.html)`(``"Cox Regression Results:\n"``)`\
`  ``cox_summary`` ``<-`` `[`summary`](https://rdrr.io/r/base/summary.html)`(``cox_model``)`\
`  `[`print`](https://rdrr.io/r/base/print.html)`(``cox_summary``$``coefficients``[``, `[`c`](https://rdrr.io/r/base/c.html)`(``"coef"``, ``"exp(coef)"``, ``"Pr(>|z|)"``)``]``)`\
`  `\
`  ``# Model performance`\
`  `[`cat`](https://rdrr.io/r/base/cat.html)`(``"\nModel Performance:\n"``)`\
`  `[`cat`](https://rdrr.io/r/base/cat.html)`(``"Concordance:"``, `[`round`](https://rdrr.io/r/base/Round.html)`(``cox_summary``$``concordance``[``1``]``, ``3``)``, ``"\n"``)`\
`  `[`cat`](https://rdrr.io/r/base/cat.html)`(``"R-squared:"``, `[`round`](https://rdrr.io/r/base/Round.html)`(``cox_summary``$``rsq``[``1``]``, ``3``)``, ``"\n"``)`\
`  `[`cat`](https://rdrr.io/r/base/cat.html)`(``"Likelihood ratio test p-value:"``, `[`round`](https://rdrr.io/r/base/Round.html)`(``cox_summary``$``logtest``[``3``]``, ``4``)``, ``"\n"``)`\
`  `\
`  ``# Hazard ratios with confidence intervals`\
`  `[`cat`](https://rdrr.io/r/base/cat.html)`(``"\nHazard Ratios (95% CI):\n"``)`\
`  ``hr_ci`` ``<-`` `[`exp`](https://rdrr.io/r/base/Log.html)`(`[`confint`](https://rdrr.io/r/stats/confint.html)`(``cox_model``)``)`\
`  ``hr_estimates`` ``<-`` `[`exp`](https://rdrr.io/r/base/Log.html)`(``cox_model``$``coefficients``)`\
`  `\
`  ``for``(``i`` ``in`` ``1``:`[`length`](https://rdrr.io/r/base/length.html)`(``hr_estimates``)``)`` ``{`\
`    ``var_name`` ``<-`` `[`names`](https://rdrr.io/r/base/names.html)`(``hr_estimates``)``[``i``]`\
`    ``hr`` ``<-`` `[`round`](https://rdrr.io/r/base/Round.html)`(``hr_estimates``[``i``]``, ``2``)`\
`    ``ci_lower`` ``<-`` `[`round`](https://rdrr.io/r/base/Round.html)`(``hr_ci``[``i``, ``1``]``, ``2``)`\
`    ``ci_upper`` ``<-`` `[`round`](https://rdrr.io/r/base/Round.html)`(``hr_ci``[``i``, ``2``]``, ``2``)`\
`    ``p_val`` ``<-`` `[`round`](https://rdrr.io/r/base/Round.html)`(``cox_summary``$``coefficients``[``i``, ``"Pr(>|z|)"``]``, ``3``)`\
`    `\
`    `[`cat`](https://rdrr.io/r/base/cat.html)`(`[`paste0`](https://rdrr.io/r/base/paste.html)`(``var_name``, ``": HR = "``, ``hr``, ``" ("``, ``ci_lower``, ``"-"``, ``ci_upper``, ``"), p = "``, ``p_val``, ``"\n"``)``)`\
`  ``}`\
`}`

### 3. Competing Risks Analysis

Handle situations where multiple types of events can occur.

\
`# Competing Risks Analysis Example`\
`# In jamovi: jsurvival > Competing Survival`\
\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"\nCompeting Risks Analysis\n"``)`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"=======================\n\n"``)`\
\
`# Create competing events data`\
`# Death from disease vs death from other causes`\
`competing_data`` ``<-`` ``ihc_molecular_comprehensive`` `[`%>%`](https://www.serdarbalci.com/jsurvival/reference/pipe.md)\
`  `[`mutate`](https://dplyr.tidyverse.org/reference/mutate.html)`(`\
`    ``# Simulate competing events`\
`    death_cause ``=`` `[`case_when`](https://dplyr.tidyverse.org/reference/case-and-replace-when.html)`(`\
`      ``Death_Event`` ``==`` ``0`` ``~`` ``"Alive"``,`\
`      ``Death_Event`` ``==`` ``1`` ``&`` ``Grade`` ``==`` ``3`` ``~`` ``"Disease"``,`\
`      ``Death_Event`` ``==`` ``1`` ``&`` ``Age`` ``>`` ``75`` ``~`` ``"Other"``,`\
`      ``Death_Event`` ``==`` ``1`` ``~`` `[`sample`](https://rdrr.io/r/base/sample.html)`(`[`c`](https://rdrr.io/r/base/c.html)`(``"Disease"``, ``"Other"``)``, ``1``, prob ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``0.7``, ``0.3``)``)``,`\
`      ``TRUE`` ``~`` ``"Alive"`\
`    ``)``,`\
`    `\
`    ``# Competing event indicator`\
`    event_type ``=`` `[`case_when`](https://dplyr.tidyverse.org/reference/case-and-replace-when.html)`(`\
`      ``death_cause`` ``==`` ``"Disease"`` ``~`` ``1``,`\
`      ``death_cause`` ``==`` ``"Other"`` ``~`` ``2``,`\
`      ``TRUE`` ``~`` ``0`\
`    ``)`\
`  ``)`\
\
`# Competing risks summary`\
`competing_summary`` ``<-`` ``competing_data`` `[`%>%`](https://www.serdarbalci.com/jsurvival/reference/pipe.md)\
`  `[`group_by`](https://dplyr.tidyverse.org/reference/group_by.html)`(``death_cause``)`` `[`%>%`](https://www.serdarbalci.com/jsurvival/reference/pipe.md)\
`  `[`summarise`](https://dplyr.tidyverse.org/reference/summarise.html)`(`\
`    n ``=`` `[`n`](https://dplyr.tidyverse.org/reference/context.html)`(``)``,`\
`    percentage ``=`` `[`round`](https://rdrr.io/r/base/Round.html)`(`[`n`](https://dplyr.tidyverse.org/reference/context.html)`(``)`` ``/`` `[`nrow`](https://rdrr.io/r/base/nrow.html)`(``competing_data``)`` ``*`` ``100``, ``1``)``,`\
`    median_time ``=`` `[`median`](https://rdrr.io/r/stats/median.html)`(``Overall_Survival_Months``)``,`\
`    .groups ``=`` ``'drop'`\
`  ``)`\
\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"Competing Events Summary:\n"``)`\
[`print`](https://rdrr.io/r/base/print.html)`(``competing_summary``)`\
\
`# Event rates by biomarker status`\
`biomarker_events`` ``<-`` ``competing_data`` `[`%>%`](https://www.serdarbalci.com/jsurvival/reference/pipe.md)\
`  `[`group_by`](https://dplyr.tidyverse.org/reference/group_by.html)`(``EGFR_Mutation``, ``death_cause``)`` `[`%>%`](https://www.serdarbalci.com/jsurvival/reference/pipe.md)\
`  `[`summarise`](https://dplyr.tidyverse.org/reference/summarise.html)`(``n ``=`` `[`n`](https://dplyr.tidyverse.org/reference/context.html)`(``)``, .groups ``=`` ``'drop'``)`` `[`%>%`](https://www.serdarbalci.com/jsurvival/reference/pipe.md)\
`  `[`group_by`](https://dplyr.tidyverse.org/reference/group_by.html)`(``EGFR_Mutation``)`` `[`%>%`](https://www.serdarbalci.com/jsurvival/reference/pipe.md)\
`  `[`mutate`](https://dplyr.tidyverse.org/reference/mutate.html)`(``percentage ``=`` `[`round`](https://rdrr.io/r/base/Round.html)`(``n`` ``/`` `[`sum`](https://rdrr.io/r/base/sum.html)`(``n``)`` ``*`` ``100``, ``1``)``)`\
\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"\nEvent Rates by EGFR Status:\n"``)`\
[`print`](https://rdrr.io/r/base/print.html)`(``biomarker_events``)`\
\
`# Clinical interpretation`\
`disease_death_rate`` ``<-`` `[`mean`](https://rdrr.io/r/base/mean.html)`(``competing_data``$``death_cause`` ``==`` ``"Disease"``)`` ``*`` ``100`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"\nClinical Interpretation:\n"``)`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"Disease-specific death rate:"``, `[`round`](https://rdrr.io/r/base/Round.html)`(``disease_death_rate``, ``1``)``, ``"%\n"``)`\
\
`if``(``disease_death_rate`` ``>`` ``50``)`` ``{`\
`  `[`cat`](https://rdrr.io/r/base/cat.html)`(``"Conclusion: Disease is the predominant cause of death\n"``)`\
`}`` ``else`` ``{`\
`  `[`cat`](https://rdrr.io/r/base/cat.html)`(``"Conclusion: Competing causes of death are significant\n"``)`\
`}`

## Biomarker Survival Analysis

### Molecular Stratification

Evaluate prognostic impact of molecular biomarkers.

\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"Molecular Biomarker Survival Analysis\n"``)`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"====================================\n\n"``)`\
\
`# Multiple biomarker analysis`\
`biomarkers`` ``<-`` `[`c`](https://rdrr.io/r/base/c.html)`(``"EGFR_Mutation"``, ``"MSI_Status"``, ``"HER2_IHC"``)`\
\
`for``(``biomarker`` ``in`` ``biomarkers``)`` ``{`\
`  `[`cat`](https://rdrr.io/r/base/cat.html)`(`[`paste0`](https://rdrr.io/r/base/paste.html)`(``"Survival Analysis for "``, ``biomarker``, ``":\n"``)``)`\
`  `[`cat`](https://rdrr.io/r/base/cat.html)`(`[`paste0`](https://rdrr.io/r/base/paste.html)`(`[`rep`](https://rdrr.io/r/base/rep.html)`(``"-"``, `[`nchar`](https://rdrr.io/r/base/nchar.html)`(``biomarker``)`` ``+`` ``25``)``, collapse ``=`` ``""``)``, ``"\n"``)`\
`  `\
`  ``# Create survival object`\
`  ``surv_obj`` ``<-`` `[`Surv`](https://rdrr.io/pkg/survival/man/Surv.html)`(``ihc_molecular_comprehensive``$``Overall_Survival_Months``,`\
`                   ``ihc_molecular_comprehensive``$``Death_Event``)`\
`  `\
`  ``# Survival by biomarker`\
`  ``formula_str`` ``<-`` `[`paste`](https://rdrr.io/r/base/paste.html)`(``"surv_obj ~"``, ``biomarker``)`\
`  ``km_biomarker`` ``<-`` `[`survfit`](https://rdrr.io/pkg/survival/man/survfit.html)`(`[`as.formula`](https://rdrr.io/r/stats/formula.html)`(``formula_str``)``, data ``=`` ``ihc_molecular_comprehensive``)`\
`  `\
`  ``# Summary statistics`\
`  ``biomarker_summary`` ``<-`` `[`summary`](https://rdrr.io/r/base/summary.html)`(``km_biomarker``)``$``table`\
`  `[`print`](https://rdrr.io/r/base/print.html)`(``biomarker_summary``)`\
`  `\
`  ``# Log-rank test`\
`  ``logrank_test`` ``<-`` `[`survdiff`](https://rdrr.io/pkg/survival/man/survdiff.html)`(`[`as.formula`](https://rdrr.io/r/stats/formula.html)`(``formula_str``)``, data ``=`` ``ihc_molecular_comprehensive``)`\
`  ``p_value`` ``<-`` ``1`` ``-`` `[`pchisq`](https://rdrr.io/r/stats/Chisquare.html)`(``logrank_test``$``chisq``, `[`length`](https://rdrr.io/r/base/length.html)`(`[`unique`](https://rdrr.io/r/base/unique.html)`(``ihc_molecular_comprehensive``[[``biomarker``]``]``)``)`` ``-`` ``1``)`\
`  `\
`  `[`cat`](https://rdrr.io/r/base/cat.html)`(``"Log-rank test p-value:"``, `[`round`](https://rdrr.io/r/base/Round.html)`(``p_value``, ``4``)``, ``"\n"``)`\
`  `\
`  ``if``(``p_value`` ``<`` ``0.05``)`` ``{`\
`    `[`cat`](https://rdrr.io/r/base/cat.html)`(``"Result: Significant prognostic biomarker\n"``)`\
`  ``}`` ``else`` ``{`\
`    `[`cat`](https://rdrr.io/r/base/cat.html)`(``"Result: Not a significant prognostic biomarker\n"``)`\
`  ``}`\
`  `[`cat`](https://rdrr.io/r/base/cat.html)`(``"\n"``)`\
`}`

### Continuous Biomarker Analysis

Evaluate continuous biomarkers like PD-L1 expression or tumor mutational
burden.

\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"Continuous Biomarker Analysis\n"``)`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"=============================\n\n"``)`\
\
`# PD-L1 TPS analysis`\
`pdl1_quartiles`` ``<-`` `[`quantile`](https://rdrr.io/r/stats/quantile.html)`(``ihc_molecular_comprehensive``$``PD_L1_TPS``, `\
`                          probs ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``0``, ``0.25``, ``0.5``, ``0.75``, ``1.0``)``)`\
\
`ihc_with_quartiles`` ``<-`` ``ihc_molecular_comprehensive`` `[`%>%`](https://www.serdarbalci.com/jsurvival/reference/pipe.md)\
`  `[`mutate`](https://dplyr.tidyverse.org/reference/mutate.html)`(`\
`    PD_L1_Quartile ``=`` `[`cut`](https://rdrr.io/r/base/cut.html)`(``PD_L1_TPS``, `\
`                        breaks ``=`` ``pdl1_quartiles``,`\
`                        labels ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``"Q1 (Low)"``, ``"Q2"``, ``"Q3"``, ``"Q4 (High)"``)``,`\
`                        include.lowest ``=`` ``TRUE``)``,`\
`    `\
`    PD_L1_Clinical ``=`` `[`case_when`](https://dplyr.tidyverse.org/reference/case-and-replace-when.html)`(`\
`      ``PD_L1_TPS`` ``<`` ``1`` ``~`` ``"Negative (<1%)"``,`\
`      ``PD_L1_TPS`` ``<`` ``50`` ``~`` ``"Low Positive (1-49%)"``,`\
`      ``TRUE`` ``~`` ``"High Positive (>=50%)"`\
`    ``)`\
`  ``)`\
\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"PD-L1 TPS Distribution:\n"``)`\
`pdl1_dist`` ``<-`` `[`table`](https://rdrr.io/r/base/table.html)`(``ihc_with_quartiles``$``PD_L1_Clinical``)`\
[`print`](https://rdrr.io/r/base/print.html)`(``pdl1_dist``)`\
\
`# Survival by PD-L1 clinical categories`\
`if``(`[`requireNamespace`](https://rdrr.io/r/base/ns-load.html)`(``"survival"``, quietly ``=`` ``TRUE``)``)`` ``{`\
`  ``surv_obj`` ``<-`` `[`Surv`](https://rdrr.io/pkg/survival/man/Surv.html)`(``ihc_with_quartiles``$``Overall_Survival_Months``,`\
`                   ``ihc_with_quartiles``$``Death_Event``)`\
`  `\
`  ``km_pdl1`` ``<-`` `[`survfit`](https://rdrr.io/pkg/survival/man/survfit.html)`(``surv_obj`` ``~`` ``PD_L1_Clinical``, data ``=`` ``ihc_with_quartiles``)`\
`  `\
`  `[`cat`](https://rdrr.io/r/base/cat.html)`(``"\nSurvival by PD-L1 Expression Level:\n"``)`\
`  ``pdl1_summary`` ``<-`` `[`summary`](https://rdrr.io/r/base/summary.html)`(``km_pdl1``)``$``table`\
`  `[`print`](https://rdrr.io/r/base/print.html)`(``pdl1_summary``)`\
`  `\
`  ``# Test for trend`\
`  ``logrank_pdl1`` ``<-`` `[`survdiff`](https://rdrr.io/pkg/survival/man/survdiff.html)`(``surv_obj`` ``~`` ``PD_L1_Clinical``, data ``=`` ``ihc_with_quartiles``)`\
`  ``p_value_pdl1`` ``<-`` ``1`` ``-`` `[`pchisq`](https://rdrr.io/r/stats/Chisquare.html)`(``logrank_pdl1``$``chisq``, ``2``)`\
`  `\
`  `[`cat`](https://rdrr.io/r/base/cat.html)`(``"Log-rank test p-value:"``, `[`round`](https://rdrr.io/r/base/Round.html)`(``p_value_pdl1``, ``4``)``, ``"\n"``)`\
`  `\
`  ``# Tumor mutational burden analysis`\
`  ``tmb_median`` ``<-`` `[`median`](https://rdrr.io/r/stats/median.html)`(``ihc_molecular_comprehensive``$``Tumor_Mutational_Burden``)`\
`  ``tmb_high`` ``<-`` ``ihc_molecular_comprehensive``$``Tumor_Mutational_Burden`` ``>=`` ``tmb_median`\
`  `\
`  `[`cat`](https://rdrr.io/r/base/cat.html)`(``"\nTumor Mutational Burden Analysis:\n"``)`\
`  `[`cat`](https://rdrr.io/r/base/cat.html)`(``"Median TMB:"``, ``tmb_median``, ``"mutations/Mb\n"``)`\
`  `[`cat`](https://rdrr.io/r/base/cat.html)`(``"TMB-High cases:"``, `[`sum`](https://rdrr.io/r/base/sum.html)`(``tmb_high``)``, ``"("``, `[`round`](https://rdrr.io/r/base/Round.html)`(`[`mean`](https://rdrr.io/r/base/mean.html)`(``tmb_high``)`` ``*`` ``100``, ``1``)``, ``"%)\n"``)`\
`  `\
`  ``# TMB survival analysis`\
`  ``km_tmb`` ``<-`` `[`survfit`](https://rdrr.io/pkg/survival/man/survfit.html)`(``surv_obj`` ``~`` ``tmb_high``, data ``=`` ``ihc_molecular_comprehensive``)`\
`  ``tmb_summary`` ``<-`` `[`summary`](https://rdrr.io/r/base/summary.html)`(``km_tmb``)``$``table`\
`  `\
`  `[`cat`](https://rdrr.io/r/base/cat.html)`(``"Survival by TMB Status:\n"``)`\
`  `[`print`](https://rdrr.io/r/base/print.html)`(``tmb_summary``)`\
`}`

## Advanced Applications

### Multivariable Prognostic Models

Develop comprehensive prognostic models incorporating multiple
biomarkers.

\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"Multivariable Prognostic Model Development\n"``)`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"=========================================\n\n"``)`\
\
`if``(`[`requireNamespace`](https://rdrr.io/r/base/ns-load.html)`(``"survival"``, quietly ``=`` ``TRUE``)``)`` ``{`\
`  ``# Comprehensive prognostic model`\
`  ``prog_model`` ``<-`` `[`coxph`](https://rdrr.io/pkg/survival/man/coxph.html)`(`[`Surv`](https://rdrr.io/pkg/survival/man/Surv.html)`(``Overall_Survival_Months``, ``Death_Event``)`` ``~`` `\
`                      ``Age`` ``+`` ``Grade`` ``+`` `\
`                      ``EGFR_Mutation`` ``+`` ``MSI_Status`` ``+`` `\
`                      ``PD_L1_TPS`` ``+`` ``Tumor_Mutational_Burden``,`\
`                      data ``=`` ``ihc_molecular_comprehensive``)`\
`  `\
`  ``# Model summary`\
`  ``prog_summary`` ``<-`` `[`summary`](https://rdrr.io/r/base/summary.html)`(``prog_model``)`\
`  `\
`  `[`cat`](https://rdrr.io/r/base/cat.html)`(``"Comprehensive Prognostic Model:\n"``)`\
`  `[`print`](https://rdrr.io/r/base/print.html)`(``prog_summary``$``coefficients``[``, `[`c`](https://rdrr.io/r/base/c.html)`(``"coef"``, ``"exp(coef)"``, ``"Pr(>|z|)"``)``]``)`\
`  `\
`  ``# Model performance metrics`\
`  `[`cat`](https://rdrr.io/r/base/cat.html)`(``"\nModel Performance:\n"``)`\
`  `[`cat`](https://rdrr.io/r/base/cat.html)`(``"Concordance index:"``, `[`round`](https://rdrr.io/r/base/Round.html)`(``prog_summary``$``concordance``[``1``]``, ``3``)``, ``"\n"``)`\
`  `[`cat`](https://rdrr.io/r/base/cat.html)`(``"Standard error:"``, `[`round`](https://rdrr.io/r/base/Round.html)`(``prog_summary``$``concordance``[``2``]``, ``3``)``, ``"\n"``)`\
`  `\
`  ``# Risk score calculation`\
`  ``risk_scores`` ``<-`` `[`predict`](https://rdrr.io/r/stats/predict.html)`(``prog_model``, type ``=`` ``"risk"``)`\
`  ``risk_tertiles`` ``<-`` `[`cut`](https://rdrr.io/r/base/cut.html)`(``risk_scores``, `\
`                      breaks ``=`` `[`quantile`](https://rdrr.io/r/stats/quantile.html)`(``risk_scores``, probs ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``0``, ``1``/``3``, ``2``/``3``, ``1``)``)``,`\
`                      labels ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``"Low Risk"``, ``"Intermediate Risk"``, ``"High Risk"``)``,`\
`                      include.lowest ``=`` ``TRUE``)`\
`  `\
`  ``# Risk group validation`\
`  ``risk_validation`` ``<-`` ``ihc_molecular_comprehensive`` `[`%>%`](https://www.serdarbalci.com/jsurvival/reference/pipe.md)\
`    `[`mutate`](https://dplyr.tidyverse.org/reference/mutate.html)`(``Risk_Group ``=`` ``risk_tertiles``)`` `[`%>%`](https://www.serdarbalci.com/jsurvival/reference/pipe.md)\
`    `[`group_by`](https://dplyr.tidyverse.org/reference/group_by.html)`(``Risk_Group``)`` `[`%>%`](https://www.serdarbalci.com/jsurvival/reference/pipe.md)\
`    `[`summarise`](https://dplyr.tidyverse.org/reference/summarise.html)`(`\
`      n ``=`` `[`n`](https://dplyr.tidyverse.org/reference/context.html)`(``)``,`\
`      events ``=`` `[`sum`](https://rdrr.io/r/base/sum.html)`(``Death_Event``)``,`\
`      event_rate ``=`` `[`round`](https://rdrr.io/r/base/Round.html)`(`[`mean`](https://rdrr.io/r/base/mean.html)`(``Death_Event``)`` ``*`` ``100``, ``1``)``,`\
`      median_survival ``=`` `[`median`](https://rdrr.io/r/stats/median.html)`(``Overall_Survival_Months``)``,`\
`      .groups ``=`` ``'drop'`\
`    ``)`\
`  `\
`  `[`cat`](https://rdrr.io/r/base/cat.html)`(``"\nRisk Group Validation:\n"``)`\
`  `[`print`](https://rdrr.io/r/base/print.html)`(``risk_validation``)`\
`  `\
`  ``# Test risk stratification`\
`  ``surv_risk`` ``<-`` `[`Surv`](https://rdrr.io/pkg/survival/man/Surv.html)`(``ihc_molecular_comprehensive``$``Overall_Survival_Months``,`\
`                    ``ihc_molecular_comprehensive``$``Death_Event``)`\
`  `\
`  ``km_risk`` ``<-`` `[`survfit`](https://rdrr.io/pkg/survival/man/survfit.html)`(``surv_risk`` ``~`` ``risk_tertiles``)`\
`  ``logrank_risk`` ``<-`` `[`survdiff`](https://rdrr.io/pkg/survival/man/survdiff.html)`(``surv_risk`` ``~`` ``risk_tertiles``)`\
`  ``p_value_risk`` ``<-`` ``1`` ``-`` `[`pchisq`](https://rdrr.io/r/stats/Chisquare.html)`(``logrank_risk``$``chisq``, ``2``)`\
`  `\
`  `[`cat`](https://rdrr.io/r/base/cat.html)`(``"Risk stratification p-value:"``, `[`round`](https://rdrr.io/r/base/Round.html)`(``p_value_risk``, ``4``)``, ``"\n"``)`\
`  `\
`  ``if``(``p_value_risk`` ``<`` ``0.001``)`` ``{`\
`    `[`cat`](https://rdrr.io/r/base/cat.html)`(``"Conclusion: Excellent risk stratification achieved\n"``)`\
`  ``}`` ``else`` ``if``(``p_value_risk`` ``<`` ``0.05``)`` ``{`\
`    `[`cat`](https://rdrr.io/r/base/cat.html)`(``"Conclusion: Significant risk stratification achieved\n"``)`\
`  ``}`` ``else`` ``{`\
`    `[`cat`](https://rdrr.io/r/base/cat.html)`(``"Conclusion: Risk stratification needs improvement\n"``)`\
`  ``}`\
`}`

## Integration with Other Modules

jsurvival works seamlessly with other ClinicoPath modules:

### Connection to ClinicoPathDescriptives

- Baseline characteristics inform survival model covariates
- Quality metrics validate survival endpoint reliability
- Descriptive statistics support survival study design

### Connection to meddecide

- Survival analysis provides time-to-event data for decision trees
- Hazard ratios inform Markov model transition probabilities
- Prognostic models support treatment decision algorithms

### Connection to jjstatsplot

- Survival curves and forest plots enhance presentation
- Statistical visualization supports survival analysis interpretation
- Publication-ready graphics for survival studies

## Best Practices

### Study Design Considerations

1.  **Follow-up Time**: Adequate duration to observe events of interest
2.  **Censoring**: Understand and appropriately handle censored
    observations
3.  **Sample Size**: Power calculations for survival studies
4.  **Endpoint Definition**: Clear, objective, and clinically meaningful
    endpoints
5.  **Covariate Collection**: Comprehensive baseline and time-dependent
    variables

### Statistical Analysis Guidelines

1.  **Proportional Hazards**: Test and address violations when necessary
2.  **Model Building**: Use principled variable selection approaches
3.  **Validation**: Internal and external validation of prognostic
    models
4.  **Missing Data**: Appropriate handling of incomplete observations
5.  **Multiple Testing**: Adjust for multiple comparisons when
    appropriate

### Reporting Standards

1.  **STROBE Guidelines**: Follow reporting guidelines for observational
    studies
2.  **Complete Reporting**: Include all relevant model diagnostics
3.  **Clinical Interpretation**: Translate statistical findings to
    clinical relevance
4.  **Limitations**: Discuss study limitations and potential biases
5.  **Reproducibility**: Provide sufficient detail for study replication

## Conclusion

jsurvival provides comprehensive tools for modern survival analysis in
clinical research, from basic Kaplan-Meier curves to sophisticated
prognostic modeling. The integration with molecular biomarker data and
other ClinicoPath modules makes it essential for contemporary oncology
research and precision medicine applications.

### Next Steps

To explore specific survival analysis techniques:

- **Advanced Methods**: See detailed survival analysis vignettes
- **Biomarker Analysis**: Explore molecular prognostic factor evaluation
- **Model Development**: Learn comprehensive prognostic model building
- **Clinical Applications**: Study real-world survival analysis examples

------------------------------------------------------------------------

*This introduction provides the foundation for using jsurvival in
clinical research. Explore the detailed vignettes for specific
techniques and advanced applications.*
