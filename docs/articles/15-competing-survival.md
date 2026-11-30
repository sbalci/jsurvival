# jSurvival 15: Competing Survival Analysis

## Introduction

Competing survival analysis is essential when patients can experience
multiple types of events that prevent the occurrence of the primary
event of interest. The **competingsurvival** function in jSurvival
provides comprehensive tools for analyzing overall survival,
cause-specific survival, and competing risks scenarios using advanced
statistical methods.

**Learning Objectives:**

- Understand the differences between overall, cause-specific, and
  competing risks survival analysis
- Master the application of Fine-Gray subdistribution hazard models
- Interpret cumulative incidence functions in competing risks scenarios
- Apply competing survival methods to real-world clinical datasets
- Create publication-ready competing risks plots and tables
- Understand when to use each type of survival analysis

### Module Overview

The **competingsurvival** function provides three complementary analysis
approaches:

#### 1. **Overall Survival Analysis**

- **Purpose**: Analyze all-cause mortality regardless of specific cause
- **Event Definition**: Any death (disease-related or other causes)
  vs. alive
- **Use Cases**: Primary endpoint in many clinical trials, population
  health studies
- **Statistical Method**: Standard Kaplan-Meier and Cox regression

#### 2. **Cause-Specific Survival Analysis**

- **Purpose**: Focus exclusively on disease-specific deaths
- **Event Definition**: Disease death vs. censored (including other
  deaths)
- **Use Cases**: When other causes of death are considered nuisance
  events
- **Limitation**: May overestimate survival if competing risks are
  substantial

#### 3. **Competing Risks Analysis**

- **Purpose**: Account for multiple competing events simultaneously
- **Event Definition**: Disease death vs. other death vs. alive outcomes
- **Statistical Method**: Fine-Gray subdistribution hazard model with
  cumulative incidence functions
- **Advantage**: Provides realistic probability estimates accounting for
  competition

\
[`library`](https://rdrr.io/r/base/library.html)`(``ClinicoPath``)`\
[`library`](https://rdrr.io/r/base/library.html)`(`[`survival`](https://github.com/therneau/survival)`)`\
[`library`](https://rdrr.io/r/base/library.html)`(`[`dplyr`](https://dplyr.tidyverse.org)`)`

## Getting Started

### Sample Data Overview

We’ll use a comprehensive competing survival dataset designed
specifically for this analysis type.

\
`# Load competing survival data`\
[`data`](https://rdrr.io/r/utils/data.html)`(``competing_survival_data``)`\
\
`# Dataset overview`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"Dataset dimensions:"``, `[`nrow`](https://rdrr.io/r/base/nrow.html)`(``competing_survival_data``)``, ``"×"``, `[`ncol`](https://rdrr.io/r/base/nrow.html)`(``competing_survival_data``)``, ``"\n"``)`\
\
`# Key survival variables`\
`survival_vars`` ``<-`` `[`c`](https://rdrr.io/r/base/c.html)`(``"Overall_Time"``, ``"Outcome"``)`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"Survival variables:"``, `[`paste`](https://rdrr.io/r/base/paste.html)`(``survival_vars``, collapse ``=`` ``", "``)``, ``"\n"``)`\
\
`# Explanatory variables for stratification`\
`explanatory_vars`` ``<-`` `[`c`](https://rdrr.io/r/base/c.html)`(``"Treatment"``, ``"Tumor_Stage"``, ``"EGFR_Status"``, ``"Grade"``)`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"Explanatory variables:"``, `[`paste`](https://rdrr.io/r/base/paste.html)`(``explanatory_vars``, collapse ``=`` ``", "``)``, ``"\n"``)`\
\
`# Outcome distribution`\
`outcome_summary`` ``<-`` ``competing_survival_data`` `[`%>%`](https://www.serdarbalci.com/jsurvival/reference/pipe.md)\
`  `[`group_by`](https://dplyr.tidyverse.org/reference/group_by.html)`(``Outcome``)`` `[`%>%`](https://www.serdarbalci.com/jsurvival/reference/pipe.md)\
`  `[`summarise`](https://dplyr.tidyverse.org/reference/summarise.html)`(`\
`    n ``=`` `[`n`](https://dplyr.tidyverse.org/reference/context.html)`(``)``,`\
`    percentage ``=`` `[`round`](https://rdrr.io/r/base/Round.html)`(`[`n`](https://dplyr.tidyverse.org/reference/context.html)`(``)`` ``/`` `[`nrow`](https://rdrr.io/r/base/nrow.html)`(``competing_survival_data``)`` ``*`` ``100``, ``1``)``,`\
`    median_time ``=`` `[`round`](https://rdrr.io/r/base/Round.html)`(`[`median`](https://rdrr.io/r/stats/median.html)`(``Overall_Time``)``, ``1``)``,`\
`    .groups ``=`` ``"drop"`\
`  ``)`\
\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"\nOutcome Distribution:\n"``)`\
[`print`](https://rdrr.io/r/base/print.html)`(``outcome_summary``)`\
\
`# Treatment group summary`\
`treatment_outcome`` ``<-`` ``competing_survival_data`` `[`%>%`](https://www.serdarbalci.com/jsurvival/reference/pipe.md)\
`  `[`group_by`](https://dplyr.tidyverse.org/reference/group_by.html)`(``Treatment``, ``Outcome``)`` `[`%>%`](https://www.serdarbalci.com/jsurvival/reference/pipe.md)\
`  `[`summarise`](https://dplyr.tidyverse.org/reference/summarise.html)`(``n ``=`` `[`n`](https://dplyr.tidyverse.org/reference/context.html)`(``)``, .groups ``=`` ``"drop"``)`` `[`%>%`](https://www.serdarbalci.com/jsurvival/reference/pipe.md)\
`  ``tidyr``::`[`pivot_wider`](https://tidyr.tidyverse.org/reference/pivot_wider.html)`(``names_from ``=`` ``Outcome``, values_from ``=`` ``n``, values_fill ``=`` ``0``)`\
\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"\nTreatment by Outcome:\n"``)`\
[`print`](https://rdrr.io/r/base/print.html)`(``treatment_outcome``)`

## Core Competing Survival Analysis

### 1. Overall Survival Analysis

Analyze all-cause mortality treating any death as an event.

\
`# Overall Survival Analysis Example`\
`# In jamovi: Survival > Competing Survival > Analysis Type: Overall`\
\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"Overall Survival Analysis\n"``)`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"========================\n\n"``)`\
\
`if`` ``(`[`requireNamespace`](https://rdrr.io/r/base/ns-load.html)`(``"survival"``, quietly ``=`` ``TRUE``)`` ``&&`\
`  `[`requireNamespace`](https://rdrr.io/r/base/ns-load.html)`(``"finalfit"``, quietly ``=`` ``TRUE``)``)`` ``{`\
`  ``# Create overall survival indicator`\
`  ``os_data`` ``<-`` ``competing_survival_data`` `[`%>%`](https://www.serdarbalci.com/jsurvival/reference/pipe.md)\
`    `[`mutate`](https://dplyr.tidyverse.org/reference/mutate.html)`(`\
`      death_overall ``=`` `[`ifelse`](https://rdrr.io/r/base/ifelse.html)`(``Outcome`` `[`%in%`](https://rdrr.io/r/base/match.html)` `[`c`](https://rdrr.io/r/base/c.html)`(``"Dead_of_Disease"``, ``"Dead_of_Other"``)``, ``1``, ``0``)`\
`    ``)`\
\
`  ``# Kaplan-Meier analysis by treatment`\
`  ``surv_obj`` ``<-`` `[`Surv`](https://rdrr.io/pkg/survival/man/Surv.html)`(``os_data``$``Overall_Time``, ``os_data``$``death_overall``)`\
`  ``km_overall`` ``<-`` `[`survfit`](https://rdrr.io/pkg/survival/man/survfit.html)`(``surv_obj`` ``~`` ``Treatment``, data ``=`` ``os_data``)`\
\
`  `[`cat`](https://rdrr.io/r/base/cat.html)`(``"Overall Survival Summary by Treatment:\n"``)`\
`  ``os_summary`` ``<-`` `[`summary`](https://rdrr.io/r/base/summary.html)`(``km_overall``, times ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``6``, ``12``, ``24``, ``36``)``)``$``table`\
`  `[`print`](https://rdrr.io/r/base/print.html)`(``os_summary``)`\
\
`  ``# Log-rank test`\
`  ``logrank_test`` ``<-`` `[`survdiff`](https://rdrr.io/pkg/survival/man/survdiff.html)`(``surv_obj`` ``~`` ``Treatment``, data ``=`` ``os_data``)`\
`  ``p_value`` ``<-`` ``1`` ``-`` `[`pchisq`](https://rdrr.io/r/stats/Chisquare.html)`(``logrank_test``$``chisq``, ``1``)`\
\
`  `[`cat`](https://rdrr.io/r/base/cat.html)`(``"\nLog-rank Test Results:\n"``)`\
`  `[`cat`](https://rdrr.io/r/base/cat.html)`(``"Chi-square statistic:"``, `[`round`](https://rdrr.io/r/base/Round.html)`(``logrank_test``$``chisq``, ``3``)``, ``"\n"``)`\
`  `[`cat`](https://rdrr.io/r/base/cat.html)`(``"P-value:"``, `[`round`](https://rdrr.io/r/base/Round.html)`(``p_value``, ``4``)``, ``"\n"``)`\
\
`  ``if`` ``(``p_value`` ``<`` ``0.05``)`` ``{`\
`    `[`cat`](https://rdrr.io/r/base/cat.html)`(``"Conclusion: Significant difference in overall survival by treatment\n"``)`\
`  ``}`` ``else`` ``{`\
`    `[`cat`](https://rdrr.io/r/base/cat.html)`(``"Conclusion: No significant difference in overall survival by treatment\n"``)`\
`  ``}`\
\
`  ``# Cox regression for hazard ratio`\
`  ``cox_model`` ``<-`` `[`coxph`](https://rdrr.io/pkg/survival/man/coxph.html)`(``surv_obj`` ``~`` ``Treatment``, data ``=`` ``os_data``)`\
`  ``hr`` ``<-`` `[`exp`](https://rdrr.io/r/base/Log.html)`(``cox_model``$``coefficients``)`\
`  ``hr_ci`` ``<-`` `[`exp`](https://rdrr.io/r/base/Log.html)`(`[`confint`](https://rdrr.io/r/stats/confint.html)`(``cox_model``)``)`\
\
`  `[`cat`](https://rdrr.io/r/base/cat.html)`(``"\nHazard Ratio Analysis:\n"``)`\
`  `[`cat`](https://rdrr.io/r/base/cat.html)`(``"Hazard Ratio:"``, `[`round`](https://rdrr.io/r/base/Round.html)`(``hr``, ``2``)``, ``"\n"``)`\
`  `[`cat`](https://rdrr.io/r/base/cat.html)`(``"95% Confidence Interval:"``, `[`round`](https://rdrr.io/r/base/Round.html)`(``hr_ci``[``1``]``, ``2``)``, ``"-"``, `[`round`](https://rdrr.io/r/base/Round.html)`(``hr_ci``[``2``]``, ``2``)``, ``"\n"``)`\
\
`  ``treatment_levels`` ``<-`` `[`levels`](https://rdrr.io/r/base/levels.html)`(``os_data``$``Treatment``)`\
`  `[`cat`](https://rdrr.io/r/base/cat.html)`(``"Interpretation:"``, ``treatment_levels``[``2``]``, ``"vs"``, ``treatment_levels``[``1``]``, ``"\n"``)`\
`}`

### 2. Cause-Specific Survival Analysis

Focus exclusively on disease-specific deaths, treating other deaths as
censored.

\
`# Cause-Specific Survival Analysis Example`\
`# In jamovi: jSurvival > Competing Survival > Analysis Type: Cause Specific`\
\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"\nCause-Specific Survival Analysis\n"``)`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"=================================\n\n"``)`\
\
`if`` ``(`[`requireNamespace`](https://rdrr.io/r/base/ns-load.html)`(``"survival"``, quietly ``=`` ``TRUE``)`` ``&&`\
`  `[`requireNamespace`](https://rdrr.io/r/base/ns-load.html)`(``"finalfit"``, quietly ``=`` ``TRUE``)``)`` ``{`\
`  ``# Create cause-specific survival indicator`\
`  ``css_data`` ``<-`` ``competing_survival_data`` `[`%>%`](https://www.serdarbalci.com/jsurvival/reference/pipe.md)\
`    `[`mutate`](https://dplyr.tidyverse.org/reference/mutate.html)`(`\
`      death_disease ``=`` `[`ifelse`](https://rdrr.io/r/base/ifelse.html)`(``Outcome`` ``==`` ``"Dead_of_Disease"``, ``1``, ``0``)`\
`    ``)`\
\
`  ``# Kaplan-Meier analysis for disease-specific survival`\
`  ``surv_css`` ``<-`` `[`Surv`](https://rdrr.io/pkg/survival/man/Surv.html)`(``css_data``$``Overall_Time``, ``css_data``$``death_disease``)`\
`  ``km_css`` ``<-`` `[`survfit`](https://rdrr.io/pkg/survival/man/survfit.html)`(``surv_css`` ``~`` ``Treatment``, data ``=`` ``css_data``)`\
\
`  `[`cat`](https://rdrr.io/r/base/cat.html)`(``"Cause-Specific Survival Summary by Treatment:\n"``)`\
`  ``css_summary`` ``<-`` `[`summary`](https://rdrr.io/r/base/summary.html)`(``km_css``, times ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``6``, ``12``, ``24``, ``36``)``)``$``table`\
`  `[`print`](https://rdrr.io/r/base/print.html)`(``css_summary``)`\
\
`  ``# Log-rank test for cause-specific survival`\
`  ``logrank_css`` ``<-`` `[`survdiff`](https://rdrr.io/pkg/survival/man/survdiff.html)`(``surv_css`` ``~`` ``Treatment``, data ``=`` ``css_data``)`\
`  ``p_css`` ``<-`` ``1`` ``-`` `[`pchisq`](https://rdrr.io/r/stats/Chisquare.html)`(``logrank_css``$``chisq``, ``1``)`\
\
`  `[`cat`](https://rdrr.io/r/base/cat.html)`(``"\nCause-Specific Log-rank Test:\n"``)`\
`  `[`cat`](https://rdrr.io/r/base/cat.html)`(``"Chi-square statistic:"``, `[`round`](https://rdrr.io/r/base/Round.html)`(``logrank_css``$``chisq``, ``3``)``, ``"\n"``)`\
`  `[`cat`](https://rdrr.io/r/base/cat.html)`(``"P-value:"``, `[`round`](https://rdrr.io/r/base/Round.html)`(``p_css``, ``4``)``, ``"\n"``)`\
\
`  ``# Cox regression for cause-specific hazard ratio`\
`  ``cox_css`` ``<-`` `[`coxph`](https://rdrr.io/pkg/survival/man/coxph.html)`(``surv_css`` ``~`` ``Treatment``, data ``=`` ``css_data``)`\
`  ``hr_css`` ``<-`` `[`exp`](https://rdrr.io/r/base/Log.html)`(``cox_css``$``coefficients``)`\
`  ``hr_ci_css`` ``<-`` `[`exp`](https://rdrr.io/r/base/Log.html)`(`[`confint`](https://rdrr.io/r/stats/confint.html)`(``cox_css``)``)`\
\
`  `[`cat`](https://rdrr.io/r/base/cat.html)`(``"\nCause-Specific Hazard Ratio:\n"``)`\
`  `[`cat`](https://rdrr.io/r/base/cat.html)`(``"Hazard Ratio:"``, `[`round`](https://rdrr.io/r/base/Round.html)`(``hr_css``, ``2``)``, ``"\n"``)`\
`  `[`cat`](https://rdrr.io/r/base/cat.html)`(``"95% Confidence Interval:"``, `[`round`](https://rdrr.io/r/base/Round.html)`(``hr_ci_css``[``1``]``, ``2``)``, ``"-"``, `[`round`](https://rdrr.io/r/base/Round.html)`(``hr_ci_css``[``2``]``, ``2``)``, ``"\n"``)`\
\
`  ``# Compare with overall survival`\
`  `[`cat`](https://rdrr.io/r/base/cat.html)`(``"\nComparison with Overall Survival:\n"``)`\
`  `[`cat`](https://rdrr.io/r/base/cat.html)`(`\
`    ``"Disease-specific deaths:"``, `[`sum`](https://rdrr.io/r/base/sum.html)`(``css_data``$``death_disease``)``, ``"of"``, `[`nrow`](https://rdrr.io/r/base/nrow.html)`(``css_data``)``,`\
`    ``"("``, `[`round`](https://rdrr.io/r/base/Round.html)`(`[`mean`](https://rdrr.io/r/base/mean.html)`(``css_data``$``death_disease``)`` ``*`` ``100``, ``1``)``, ``"%)\n"`\
`  ``)`\
\
`  ``other_deaths`` ``<-`` `[`sum`](https://rdrr.io/r/base/sum.html)`(``competing_survival_data``$``Outcome`` ``==`` ``"Dead_of_Other"``)`\
`  `[`cat`](https://rdrr.io/r/base/cat.html)`(`\
`    ``"Other deaths:"``, ``other_deaths``, ``"("``,`\
`    `[`round`](https://rdrr.io/r/base/Round.html)`(``other_deaths`` ``/`` `[`nrow`](https://rdrr.io/r/base/nrow.html)`(``css_data``)`` ``*`` ``100``, ``1``)``, ``"%)\n"`\
`  ``)`\
\
`  ``if`` ``(``other_deaths`` ``/`` `[`nrow`](https://rdrr.io/r/base/nrow.html)`(``css_data``)`` ``>`` ``0.1``)`` ``{`\
`    `[`cat`](https://rdrr.io/r/base/cat.html)`(``"Note: Substantial competing mortality present - consider competing risks analysis\n"``)`\
`  ``}`\
`}`

### 3. Competing Risks Analysis

Account for multiple competing events using Fine-Gray subdistribution
hazard models.

\
`# Competing Risks Analysis Example`\
`# In jamovi: jSurvival > Competing Survival > Analysis Type: Competing Risk`\
\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"\nCompeting Risks Analysis\n"``)`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"=======================\n\n"``)`\
\
`if`` ``(`[`requireNamespace`](https://rdrr.io/r/base/ns-load.html)`(``"survival"``, quietly ``=`` ``TRUE``)`` ``&&`\
`  `[`requireNamespace`](https://rdrr.io/r/base/ns-load.html)`(``"finalfit"``, quietly ``=`` ``TRUE``)`` ``&&`\
`  `[`requireNamespace`](https://rdrr.io/r/base/ns-load.html)`(``"cmprsk"``, quietly ``=`` ``TRUE``)``)`` ``{`\
`  ``# Create competing risks status variable`\
`  ``crr_data`` ``<-`` ``competing_survival_data`` `[`%>%`](https://www.serdarbalci.com/jsurvival/reference/pipe.md)\
`    `[`mutate`](https://dplyr.tidyverse.org/reference/mutate.html)`(`\
`      status_crr ``=`` `[`case_when`](https://dplyr.tidyverse.org/reference/case-and-replace-when.html)`(`\
`        ``Outcome`` `[`%in%`](https://rdrr.io/r/base/match.html)` `[`c`](https://rdrr.io/r/base/c.html)`(``"Alive_w_Disease"``, ``"Alive_wo_Disease"``)`` ``~`` ``0``, ``# censored`\
`        ``Outcome`` ``==`` ``"Dead_of_Disease"`` ``~`` ``1``, ``# disease death`\
`        ``Outcome`` ``==`` ``"Dead_of_Other"`` ``~`` ``2``, ``# competing death`\
`        ``TRUE`` ``~`` ``0`\
`      ``)``,`\
`      Treatment_numeric ``=`` `[`as.numeric`](https://rdrr.io/r/base/numeric.html)`(``Treatment``)`` ``-`` ``1`` ``# for cmprsk`\
`    ``)`\
\
`  `[`cat`](https://rdrr.io/r/base/cat.html)`(``"Competing Events Summary:\n"``)`\
`  ``event_summary`` ``<-`` ``crr_data`` `[`%>%`](https://www.serdarbalci.com/jsurvival/reference/pipe.md)\
`    `[`group_by`](https://dplyr.tidyverse.org/reference/group_by.html)`(``status_crr``)`` `[`%>%`](https://www.serdarbalci.com/jsurvival/reference/pipe.md)\
`    `[`summarise`](https://dplyr.tidyverse.org/reference/summarise.html)`(`\
`      n ``=`` `[`n`](https://dplyr.tidyverse.org/reference/context.html)`(``)``,`\
`      percentage ``=`` `[`round`](https://rdrr.io/r/base/Round.html)`(`[`n`](https://dplyr.tidyverse.org/reference/context.html)`(``)`` ``/`` `[`nrow`](https://rdrr.io/r/base/nrow.html)`(``crr_data``)`` ``*`` ``100``, ``1``)``,`\
`      .groups ``=`` ``"drop"`\
`    ``)`` `[`%>%`](https://www.serdarbalci.com/jsurvival/reference/pipe.md)\
`    `[`mutate`](https://dplyr.tidyverse.org/reference/mutate.html)`(`\
`      event_type ``=`` `[`case_when`](https://dplyr.tidyverse.org/reference/case-and-replace-when.html)`(`\
`        ``status_crr`` ``==`` ``0`` ``~`` ``"Censored/Alive"``,`\
`        ``status_crr`` ``==`` ``1`` ``~`` ``"Disease Death"``,`\
`        ``status_crr`` ``==`` ``2`` ``~`` ``"Other Death"`\
`      ``)`\
`    ``)`\
`  `[`print`](https://rdrr.io/r/base/print.html)`(``event_summary``[``, `[`c`](https://rdrr.io/r/base/c.html)`(``"event_type"``, ``"n"``, ``"percentage"``)``]``)`\
\
`  ``# Fine-Gray competing risks regression`\
`  `[`library`](https://rdrr.io/r/base/library.html)`(`[`cmprsk`](https://www.R-project.org)`)`\
`  ``cuminc_result`` ``<-`` `[`cuminc`](https://rdrr.io/pkg/cmprsk/man/cuminc.html)`(`\
`    ftime ``=`` ``crr_data``$``Overall_Time``,`\
`    fstatus ``=`` ``crr_data``$``status_crr``,`\
`    group ``=`` ``crr_data``$``Treatment`\
`  ``)`\
\
`  `[`cat`](https://rdrr.io/r/base/cat.html)`(``"\nCumulative Incidence Function Results:\n"``)`\
\
`  ``# Extract cumulative incidence estimates at key time points`\
`  ``time_points`` ``<-`` `[`c`](https://rdrr.io/r/base/c.html)`(``12``, ``24``, ``36``)`\
\
`  ``for`` ``(``tp`` ``in`` ``time_points``)`` ``{`\
`    `[`cat`](https://rdrr.io/r/base/cat.html)`(`[`paste0`](https://rdrr.io/r/base/paste.html)`(``"\nAt "``, ``tp``, ``" months:\n"``)``)`\
\
`    ``# Find closest time point in results`\
`    ``for`` ``(``i`` ``in`` ``1``:`[`length`](https://rdrr.io/r/base/length.html)`(``cuminc_result``)``)`` ``{`\
`      ``group_name`` ``<-`` `[`names`](https://rdrr.io/r/base/names.html)`(``cuminc_result``)``[``i``]`\
`      ``times`` ``<-`` ``cuminc_result``[[``i``]``]``$``time`\
`      ``est`` ``<-`` ``cuminc_result``[[``i``]``]``$``est`\
\
`      ``closest_idx`` ``<-`` `[`which.min`](https://rdrr.io/r/base/which.min.html)`(`[`abs`](https://rdrr.io/r/base/MathFun.html)`(``times`` ``-`` ``tp``)``)`\
`      ``if`` ``(`[`length`](https://rdrr.io/r/base/length.html)`(``closest_idx``)`` ``>`` ``0``)`` ``{`\
`        `[`cat`](https://rdrr.io/r/base/cat.html)`(`[`paste0`](https://rdrr.io/r/base/paste.html)`(``group_name``, ``": "``, `[`round`](https://rdrr.io/r/base/Round.html)`(``est``[``closest_idx``]`` ``*`` ``100``, ``1``)``, ``"%\n"``)``)`\
`      ``}`\
`    ``}`\
`  ``}`\
\
`  ``# Fine-Gray regression for treatment effect`\
`  ``crr_fit`` ``<-`` `[`crr`](https://rdrr.io/pkg/cmprsk/man/crr.html)`(`\
`    ftime ``=`` ``crr_data``$``Overall_Time``,`\
`    fstatus ``=`` ``crr_data``$``status_crr``,`\
`    cov1 ``=`` ``crr_data``$``Treatment_numeric``,`\
`    failcode ``=`` ``1`` ``# disease death`\
`  ``)`\
\
`  `[`cat`](https://rdrr.io/r/base/cat.html)`(``"\nFine-Gray Regression Results (Disease Death):\n"``)`\
`  `[`cat`](https://rdrr.io/r/base/cat.html)`(``"Subdistribution Hazard Ratio:"``, `[`round`](https://rdrr.io/r/base/Round.html)`(`[`exp`](https://rdrr.io/r/base/Log.html)`(``crr_fit``$``coef``)``, ``2``)``, ``"\n"``)`\
`  `[`cat`](https://rdrr.io/r/base/cat.html)`(`\
`    ``"95% Confidence Interval:"``, `[`round`](https://rdrr.io/r/base/Round.html)`(`[`exp`](https://rdrr.io/r/base/Log.html)`(``crr_fit``$``coef`` ``-`` ``1.96`` ``*`` `[`sqrt`](https://rdrr.io/r/base/MathFun.html)`(``crr_fit``$``var``)``)``, ``2``)``,`\
`    ``"-"``, `[`round`](https://rdrr.io/r/base/Round.html)`(`[`exp`](https://rdrr.io/r/base/Log.html)`(``crr_fit``$``coef`` ``+`` ``1.96`` ``*`` `[`sqrt`](https://rdrr.io/r/base/MathFun.html)`(``crr_fit``$``var``)``)``, ``2``)``, ``"\n"`\
`  ``)`\
`  `[`cat`](https://rdrr.io/r/base/cat.html)`(``"P-value:"``, `[`round`](https://rdrr.io/r/base/Round.html)`(``2`` ``*`` ``(``1`` ``-`` `[`pnorm`](https://rdrr.io/r/stats/Normal.html)`(`[`abs`](https://rdrr.io/r/base/MathFun.html)`(``crr_fit``$``coef`` ``/`` `[`sqrt`](https://rdrr.io/r/base/MathFun.html)`(``crr_fit``$``var``)``)``)``)``, ``4``)``, ``"\n"``)`\
\
`  ``# Clinical interpretation`\
`  `[`cat`](https://rdrr.io/r/base/cat.html)`(``"\nClinical Interpretation:\n"``)`\
`  ``if`` ``(`[`exp`](https://rdrr.io/r/base/Log.html)`(``crr_fit``$``coef``)`` ``>`` ``1``)`` ``{`\
`    `[`cat`](https://rdrr.io/r/base/cat.html)`(``"Experimental therapy associated with higher subdistribution hazard of disease death\n"``)`\
`  ``}`` ``else`` ``{`\
`    `[`cat`](https://rdrr.io/r/base/cat.html)`(``"Experimental therapy associated with lower subdistribution hazard of disease death\n"``)`\
`  ``}`\
`}`

## Advanced Applications

### 4. Stratified Analysis by Disease Stage

Evaluate competing survival patterns across different disease stages.

\
`# Stratified Competing Risks Analysis by Tumor Stage`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"\nStratified Analysis by Tumor Stage\n"``)`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"==================================\n\n"``)`\
\
`# Stage distribution`\
`stage_dist`` ``<-`` ``competing_survival_data`` `[`%>%`](https://www.serdarbalci.com/jsurvival/reference/pipe.md)\
`  `[`group_by`](https://dplyr.tidyverse.org/reference/group_by.html)`(``Tumor_Stage``)`` `[`%>%`](https://www.serdarbalci.com/jsurvival/reference/pipe.md)\
`  `[`summarise`](https://dplyr.tidyverse.org/reference/summarise.html)`(`\
`    n ``=`` `[`n`](https://dplyr.tidyverse.org/reference/context.html)`(``)``,`\
`    disease_deaths ``=`` `[`sum`](https://rdrr.io/r/base/sum.html)`(``Outcome`` ``==`` ``"Dead_of_Disease"``)``,`\
`    other_deaths ``=`` `[`sum`](https://rdrr.io/r/base/sum.html)`(``Outcome`` ``==`` ``"Dead_of_Other"``)``,`\
`    alive ``=`` `[`sum`](https://rdrr.io/r/base/sum.html)`(``Outcome`` `[`%in%`](https://rdrr.io/r/base/match.html)` `[`c`](https://rdrr.io/r/base/c.html)`(``"Alive_w_Disease"``, ``"Alive_wo_Disease"``)``)``,`\
`    .groups ``=`` ``"drop"`\
`  ``)`` `[`%>%`](https://www.serdarbalci.com/jsurvival/reference/pipe.md)\
`  `[`mutate`](https://dplyr.tidyverse.org/reference/mutate.html)`(`\
`    disease_death_rate ``=`` `[`round`](https://rdrr.io/r/base/Round.html)`(``disease_deaths`` ``/`` ``n`` ``*`` ``100``, ``1``)``,`\
`    other_death_rate ``=`` `[`round`](https://rdrr.io/r/base/Round.html)`(``other_deaths`` ``/`` ``n`` ``*`` ``100``, ``1``)`\
`  ``)`\
\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"Disease and Other Death Rates by Stage:\n"``)`\
[`print`](https://rdrr.io/r/base/print.html)`(``stage_dist``[``, `[`c`](https://rdrr.io/r/base/c.html)`(``"Tumor_Stage"``, ``"n"``, ``"disease_death_rate"``, ``"other_death_rate"``)``]``)`\
\
`# Competing risks analysis by stage`\
`if`` ``(`[`requireNamespace`](https://rdrr.io/r/base/ns-load.html)`(``"cmprsk"``, quietly ``=`` ``TRUE``)``)`` ``{`\
`  ``stage_data`` ``<-`` ``competing_survival_data`` `[`%>%`](https://www.serdarbalci.com/jsurvival/reference/pipe.md)\
`    `[`mutate`](https://dplyr.tidyverse.org/reference/mutate.html)`(`\
`      status_crr ``=`` `[`case_when`](https://dplyr.tidyverse.org/reference/case-and-replace-when.html)`(`\
`        ``Outcome`` `[`%in%`](https://rdrr.io/r/base/match.html)` `[`c`](https://rdrr.io/r/base/c.html)`(``"Alive_w_Disease"``, ``"Alive_wo_Disease"``)`` ``~`` ``0``,`\
`        ``Outcome`` ``==`` ``"Dead_of_Disease"`` ``~`` ``1``,`\
`        ``Outcome`` ``==`` ``"Dead_of_Other"`` ``~`` ``2``,`\
`        ``TRUE`` ``~`` ``0`\
`      ``)`\
`    ``)`\
\
`  ``# Cumulative incidence by stage`\
`  ``stage_cuminc`` ``<-`` `[`cuminc`](https://rdrr.io/pkg/cmprsk/man/cuminc.html)`(`\
`    ftime ``=`` ``stage_data``$``Overall_Time``,`\
`    fstatus ``=`` ``stage_data``$``status_crr``,`\
`    group ``=`` ``stage_data``$``Tumor_Stage`\
`  ``)`\
\
`  `[`cat`](https://rdrr.io/r/base/cat.html)`(``"\nCumulative Incidence at 24 months by Stage:\n"``)`\
`  ``for`` ``(``i`` ``in`` ``1``:`[`length`](https://rdrr.io/r/base/length.html)`(``stage_cuminc``)``)`` ``{`\
`    ``group_name`` ``<-`` `[`names`](https://rdrr.io/r/base/names.html)`(``stage_cuminc``)``[``i``]`\
`    ``times`` ``<-`` ``stage_cuminc``[[``i``]``]``$``time`\
`    ``est`` ``<-`` ``stage_cuminc``[[``i``]``]``$``est`\
\
`    ``# Find 24-month estimate`\
`    ``closest_24m`` ``<-`` `[`which.min`](https://rdrr.io/r/base/which.min.html)`(`[`abs`](https://rdrr.io/r/base/MathFun.html)`(``times`` ``-`` ``24``)``)`\
`    ``if`` ``(`[`length`](https://rdrr.io/r/base/length.html)`(``closest_24m``)`` ``>`` ``0``)`` ``{`\
`      `[`cat`](https://rdrr.io/r/base/cat.html)`(`[`paste0`](https://rdrr.io/r/base/paste.html)`(``group_name``, ``": "``, `[`round`](https://rdrr.io/r/base/Round.html)`(``est``[``closest_24m``]`` ``*`` ``100``, ``1``)``, ``"%\n"``)``)`\
`    ``}`\
`  ``}`\
\
`  ``# Trend analysis across stages`\
`  ``stage_numeric`` ``<-`` `[`as.numeric`](https://rdrr.io/r/base/numeric.html)`(`[`factor`](https://rdrr.io/r/base/factor.html)`(``stage_data``$``Tumor_Stage``,`\
`    levels ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``"I"``, ``"II"``, ``"III"``, ``"IV"``)`\
`  ``)``)`\
\
`  ``stage_crr`` ``<-`` `[`crr`](https://rdrr.io/pkg/cmprsk/man/crr.html)`(`\
`    ftime ``=`` ``stage_data``$``Overall_Time``,`\
`    fstatus ``=`` ``stage_data``$``status_crr``,`\
`    cov1 ``=`` ``stage_numeric``,`\
`    failcode ``=`` ``1`\
`  ``)`\
\
`  `[`cat`](https://rdrr.io/r/base/cat.html)`(``"\nTrend Analysis Across Stages (per stage increase):\n"``)`\
`  `[`cat`](https://rdrr.io/r/base/cat.html)`(``"Subdistribution HR:"``, `[`round`](https://rdrr.io/r/base/Round.html)`(`[`exp`](https://rdrr.io/r/base/Log.html)`(``stage_crr``$``coef``)``, ``2``)``, ``"\n"``)`\
`  `[`cat`](https://rdrr.io/r/base/cat.html)`(`\
`    ``"95% CI:"``, `[`round`](https://rdrr.io/r/base/Round.html)`(`[`exp`](https://rdrr.io/r/base/Log.html)`(``stage_crr``$``coef`` ``-`` ``1.96`` ``*`` `[`sqrt`](https://rdrr.io/r/base/MathFun.html)`(``stage_crr``$``var``)``)``, ``2``)``,`\
`    ``"-"``, `[`round`](https://rdrr.io/r/base/Round.html)`(`[`exp`](https://rdrr.io/r/base/Log.html)`(``stage_crr``$``coef`` ``+`` ``1.96`` ``*`` `[`sqrt`](https://rdrr.io/r/base/MathFun.html)`(``stage_crr``$``var``)``)``, ``2``)``, ``"\n"`\
`  ``)`\
\
`  ``trend_p`` ``<-`` ``2`` ``*`` ``(``1`` ``-`` `[`pnorm`](https://rdrr.io/r/stats/Normal.html)`(`[`abs`](https://rdrr.io/r/base/MathFun.html)`(``stage_crr``$``coef`` ``/`` `[`sqrt`](https://rdrr.io/r/base/MathFun.html)`(``stage_crr``$``var``)``)``)``)`\
`  `[`cat`](https://rdrr.io/r/base/cat.html)`(``"P for trend:"``, `[`round`](https://rdrr.io/r/base/Round.html)`(``trend_p``, ``4``)``, ``"\n"``)`\
\
`  ``if`` ``(``trend_p`` ``<`` ``0.05``)`` ``{`\
`    `[`cat`](https://rdrr.io/r/base/cat.html)`(``"Conclusion: Significant trend of increasing disease death risk with advancing stage\n"``)`\
`  ``}`\
`}`

### 5. Biomarker-Based Competing Risks Analysis

Evaluate prognostic biomarkers in the context of competing risks.

\
`# Biomarker Analysis in Competing Risks Context`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"\nBiomarker Analysis: EGFR Status\n"``)`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"===============================\n\n"``)`\
\
`# EGFR status distribution`\
`egfr_summary`` ``<-`` ``competing_survival_data`` `[`%>%`](https://www.serdarbalci.com/jsurvival/reference/pipe.md)\
`  `[`group_by`](https://dplyr.tidyverse.org/reference/group_by.html)`(``EGFR_Status``, ``Outcome``)`` `[`%>%`](https://www.serdarbalci.com/jsurvival/reference/pipe.md)\
`  `[`summarise`](https://dplyr.tidyverse.org/reference/summarise.html)`(``n ``=`` `[`n`](https://dplyr.tidyverse.org/reference/context.html)`(``)``, .groups ``=`` ``"drop"``)`` `[`%>%`](https://www.serdarbalci.com/jsurvival/reference/pipe.md)\
`  `[`group_by`](https://dplyr.tidyverse.org/reference/group_by.html)`(``EGFR_Status``)`` `[`%>%`](https://www.serdarbalci.com/jsurvival/reference/pipe.md)\
`  `[`mutate`](https://dplyr.tidyverse.org/reference/mutate.html)`(`\
`    total ``=`` `[`sum`](https://rdrr.io/r/base/sum.html)`(``n``)``,`\
`    percentage ``=`` `[`round`](https://rdrr.io/r/base/Round.html)`(``n`` ``/`` ``total`` ``*`` ``100``, ``1``)`\
`  ``)`\
\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"Outcome Distribution by EGFR Status:\n"``)`\
[`print`](https://rdrr.io/r/base/print.html)`(``egfr_summary``[``, `[`c`](https://rdrr.io/r/base/c.html)`(``"EGFR_Status"``, ``"Outcome"``, ``"n"``, ``"percentage"``)``]``)`\
\
`# Competing risks analysis by EGFR status`\
`if`` ``(`[`requireNamespace`](https://rdrr.io/r/base/ns-load.html)`(``"cmprsk"``, quietly ``=`` ``TRUE``)``)`` ``{`\
`  ``egfr_data`` ``<-`` ``competing_survival_data`` `[`%>%`](https://www.serdarbalci.com/jsurvival/reference/pipe.md)\
`    `[`mutate`](https://dplyr.tidyverse.org/reference/mutate.html)`(`\
`      status_crr ``=`` `[`case_when`](https://dplyr.tidyverse.org/reference/case-and-replace-when.html)`(`\
`        ``Outcome`` `[`%in%`](https://rdrr.io/r/base/match.html)` `[`c`](https://rdrr.io/r/base/c.html)`(``"Alive_w_Disease"``, ``"Alive_wo_Disease"``)`` ``~`` ``0``,`\
`        ``Outcome`` ``==`` ``"Dead_of_Disease"`` ``~`` ``1``,`\
`        ``Outcome`` ``==`` ``"Dead_of_Other"`` ``~`` ``2``,`\
`        ``TRUE`` ``~`` ``0`\
`      ``)``,`\
`      EGFR_numeric ``=`` `[`ifelse`](https://rdrr.io/r/base/ifelse.html)`(``EGFR_Status`` ``==`` ``"Positive"``, ``1``, ``0``)`\
`    ``)`\
\
`  ``# Cumulative incidence by EGFR status`\
`  ``egfr_cuminc`` ``<-`` `[`cuminc`](https://rdrr.io/pkg/cmprsk/man/cuminc.html)`(`\
`    ftime ``=`` ``egfr_data``$``Overall_Time``,`\
`    fstatus ``=`` ``egfr_data``$``status_crr``,`\
`    group ``=`` ``egfr_data``$``EGFR_Status`\
`  ``)`\
\
`  `[`cat`](https://rdrr.io/r/base/cat.html)`(``"\nCumulative Incidence Comparison (EGFR Positive vs Negative):\n"``)`\
\
`  ``time_points`` ``<-`` `[`c`](https://rdrr.io/r/base/c.html)`(``12``, ``24``, ``36``)`\
`  ``for`` ``(``tp`` ``in`` ``time_points``)`` ``{`\
`    `[`cat`](https://rdrr.io/r/base/cat.html)`(`[`paste0`](https://rdrr.io/r/base/paste.html)`(``"\nAt "``, ``tp``, ``" months:\n"``)``)`\
\
`    ``for`` ``(``i`` ``in`` ``1``:`[`length`](https://rdrr.io/r/base/length.html)`(``egfr_cuminc``)``)`` ``{`\
`      ``group_name`` ``<-`` `[`names`](https://rdrr.io/r/base/names.html)`(``egfr_cuminc``)``[``i``]`\
`      ``times`` ``<-`` ``egfr_cuminc``[[``i``]``]``$``time`\
`      ``est`` ``<-`` ``egfr_cuminc``[[``i``]``]``$``est`\
\
`      ``closest_idx`` ``<-`` `[`which.min`](https://rdrr.io/r/base/which.min.html)`(`[`abs`](https://rdrr.io/r/base/MathFun.html)`(``times`` ``-`` ``tp``)``)`\
`      ``if`` ``(`[`length`](https://rdrr.io/r/base/length.html)`(``closest_idx``)`` ``>`` ``0``)`` ``{`\
`        `[`cat`](https://rdrr.io/r/base/cat.html)`(`[`paste0`](https://rdrr.io/r/base/paste.html)`(``"  "``, ``group_name``, ``": "``, `[`round`](https://rdrr.io/r/base/Round.html)`(``est``[``closest_idx``]`` ``*`` ``100``, ``1``)``, ``"%\n"``)``)`\
`      ``}`\
`    ``}`\
`  ``}`\
\
`  ``# Fine-Gray regression for EGFR effect`\
`  ``egfr_crr`` ``<-`` `[`crr`](https://rdrr.io/pkg/cmprsk/man/crr.html)`(`\
`    ftime ``=`` ``egfr_data``$``Overall_Time``,`\
`    fstatus ``=`` ``egfr_data``$``status_crr``,`\
`    cov1 ``=`` ``egfr_data``$``EGFR_numeric``,`\
`    failcode ``=`` ``1`\
`  ``)`\
\
`  `[`cat`](https://rdrr.io/r/base/cat.html)`(``"\nEGFR Status Effect on Disease Death (Positive vs Negative):\n"``)`\
`  `[`cat`](https://rdrr.io/r/base/cat.html)`(``"Subdistribution HR:"``, `[`round`](https://rdrr.io/r/base/Round.html)`(`[`exp`](https://rdrr.io/r/base/Log.html)`(``egfr_crr``$``coef``)``, ``2``)``, ``"\n"``)`\
`  `[`cat`](https://rdrr.io/r/base/cat.html)`(`\
`    ``"95% CI:"``, `[`round`](https://rdrr.io/r/base/Round.html)`(`[`exp`](https://rdrr.io/r/base/Log.html)`(``egfr_crr``$``coef`` ``-`` ``1.96`` ``*`` `[`sqrt`](https://rdrr.io/r/base/MathFun.html)`(``egfr_crr``$``var``)``)``, ``2``)``,`\
`    ``"-"``, `[`round`](https://rdrr.io/r/base/Round.html)`(`[`exp`](https://rdrr.io/r/base/Log.html)`(``egfr_crr``$``coef`` ``+`` ``1.96`` ``*`` `[`sqrt`](https://rdrr.io/r/base/MathFun.html)`(``egfr_crr``$``var``)``)``, ``2``)``, ``"\n"`\
`  ``)`\
\
`  ``egfr_p`` ``<-`` ``2`` ``*`` ``(``1`` ``-`` `[`pnorm`](https://rdrr.io/r/stats/Normal.html)`(`[`abs`](https://rdrr.io/r/base/MathFun.html)`(``egfr_crr``$``coef`` ``/`` `[`sqrt`](https://rdrr.io/r/base/MathFun.html)`(``egfr_crr``$``var``)``)``)``)`\
`  `[`cat`](https://rdrr.io/r/base/cat.html)`(``"P-value:"``, `[`round`](https://rdrr.io/r/base/Round.html)`(``egfr_p``, ``4``)``, ``"\n"``)`\
\
`  ``if`` ``(``egfr_p`` ``<`` ``0.05``)`` ``{`\
`    ``if`` ``(`[`exp`](https://rdrr.io/r/base/Log.html)`(``egfr_crr``$``coef``)`` ``>`` ``1``)`` ``{`\
`      `[`cat`](https://rdrr.io/r/base/cat.html)`(``"Interpretation: EGFR-positive tumors have significantly higher disease death risk\n"``)`\
`    ``}`` ``else`` ``{`\
`      `[`cat`](https://rdrr.io/r/base/cat.html)`(``"Interpretation: EGFR-positive tumors have significantly lower disease death risk\n"``)`\
`    ``}`\
`  ``}`` ``else`` ``{`\
`    `[`cat`](https://rdrr.io/r/base/cat.html)`(``"Interpretation: No significant association between EGFR status and disease death risk\n"``)`\
`  ``}`\
`}`

## Statistical Considerations

### Model Assumptions and Validation

Important considerations for competing risks analysis.

\
`# Statistical Assumptions and Model Validation`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"Statistical Considerations for Competing Risks Analysis\n"``)`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"======================================================\n\n"``)`\
\
`# Sample size considerations`\
`total_events`` ``<-`` `[`sum`](https://rdrr.io/r/base/sum.html)`(``competing_survival_data``$``Outcome`` `[`%in%`](https://rdrr.io/r/base/match.html)` `[`c`](https://rdrr.io/r/base/c.html)`(``"Dead_of_Disease"``, ``"Dead_of_Other"``)``)`\
`disease_events`` ``<-`` `[`sum`](https://rdrr.io/r/base/sum.html)`(``competing_survival_data``$``Outcome`` ``==`` ``"Dead_of_Disease"``)`\
`other_events`` ``<-`` `[`sum`](https://rdrr.io/r/base/sum.html)`(``competing_survival_data``$``Outcome`` ``==`` ``"Dead_of_Other"``)`\
\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"Sample Size Assessment:\n"``)`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"Total patients:"``, `[`nrow`](https://rdrr.io/r/base/nrow.html)`(``competing_survival_data``)``, ``"\n"``)`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"Total events:"``, ``total_events``, ``"("``, `[`round`](https://rdrr.io/r/base/Round.html)`(``total_events`` ``/`` `[`nrow`](https://rdrr.io/r/base/nrow.html)`(``competing_survival_data``)`` ``*`` ``100``, ``1``)``, ``"%)\n"``)`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"Disease deaths:"``, ``disease_events``, ``"("``, `[`round`](https://rdrr.io/r/base/Round.html)`(``disease_events`` ``/`` `[`nrow`](https://rdrr.io/r/base/nrow.html)`(``competing_survival_data``)`` ``*`` ``100``, ``1``)``, ``"%)\n"``)`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"Other deaths:"``, ``other_events``, ``"("``, `[`round`](https://rdrr.io/r/base/Round.html)`(``other_events`` ``/`` `[`nrow`](https://rdrr.io/r/base/nrow.html)`(``competing_survival_data``)`` ``*`` ``100``, ``1``)``, ``"%)\n"``)`\
\
`# Power considerations`\
`min_events_per_group`` ``<-`` ``10`\
`groups`` ``<-`` `[`length`](https://rdrr.io/r/base/length.html)`(`[`unique`](https://rdrr.io/r/base/unique.html)`(``competing_survival_data``$``Treatment``)``)`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"\nPower Considerations:\n"``)`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"Minimum events per group recommended:"``, ``min_events_per_group``, ``"\n"``)`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"Number of treatment groups:"``, ``groups``, ``"\n"``)`\
\
`disease_events_per_group`` ``<-`` ``disease_events`` ``/`` ``groups`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"Disease events per group:"``, `[`round`](https://rdrr.io/r/base/Round.html)`(``disease_events_per_group``, ``1``)``, ``"\n"``)`\
\
`if`` ``(``disease_events_per_group`` ``>=`` ``min_events_per_group``)`` ``{`\
`  `[`cat`](https://rdrr.io/r/base/cat.html)`(``"Assessment: Adequate power for disease death analysis\n"``)`\
`}`` ``else`` ``{`\
`  `[`cat`](https://rdrr.io/r/base/cat.html)`(``"Assessment: Limited power - consider longer follow-up or larger sample size\n"``)`\
`}`\
\
`# Competing risk proportion`\
`competing_proportion`` ``<-`` ``other_events`` ``/`` ``total_events`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"\nCompeting Risk Assessment:\n"``)`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"Proportion of deaths from other causes:"``, `[`round`](https://rdrr.io/r/base/Round.html)`(``competing_proportion`` ``*`` ``100``, ``1``)``, ``"%\n"``)`\
\
`if`` ``(``competing_proportion`` ``>=`` ``0.2``)`` ``{`\
`  `[`cat`](https://rdrr.io/r/base/cat.html)`(``"Recommendation: Competing risks analysis strongly recommended\n"``)`\
`  `[`cat`](https://rdrr.io/r/base/cat.html)`(``"Rationale: Substantial competing mortality may bias cause-specific analysis\n"``)`\
`}`` ``else`` ``if`` ``(``competing_proportion`` ``>=`` ``0.1``)`` ``{`\
`  `[`cat`](https://rdrr.io/r/base/cat.html)`(``"Recommendation: Consider competing risks analysis\n"``)`\
`  `[`cat`](https://rdrr.io/r/base/cat.html)`(``"Rationale: Moderate competing mortality present\n"``)`\
`}`` ``else`` ``{`\
`  `[`cat`](https://rdrr.io/r/base/cat.html)`(``"Recommendation: Cause-specific analysis may be adequate\n"``)`\
`  `[`cat`](https://rdrr.io/r/base/cat.html)`(``"Rationale: Limited competing mortality\n"``)`\
`}`\
\
`# Follow-up adequacy`\
`median_followup`` ``<-`` `[`median`](https://rdrr.io/r/stats/median.html)`(``competing_survival_data``$``Overall_Time``)`\
`max_followup`` ``<-`` `[`max`](https://rdrr.io/r/base/Extremes.html)`(``competing_survival_data``$``Overall_Time``)`\
\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"\nFollow-up Assessment:\n"``)`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"Median follow-up:"``, `[`round`](https://rdrr.io/r/base/Round.html)`(``median_followup``, ``1``)``, ``"months\n"``)`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"Maximum follow-up:"``, `[`round`](https://rdrr.io/r/base/Round.html)`(``max_followup``, ``1``)``, ``"months\n"``)`\
\
`if`` ``(``median_followup`` ``>=`` ``24``)`` ``{`\
`  `[`cat`](https://rdrr.io/r/base/cat.html)`(``"Assessment: Adequate follow-up for survival analysis\n"``)`\
`}`` ``else`` ``{`\
`  `[`cat`](https://rdrr.io/r/base/cat.html)`(``"Assessment: Limited follow-up - interpret results cautiously\n"``)`\
`}`

### Interpretation Guidelines

Framework for interpreting competing risks results.

\
`# Interpretation Guidelines for Competing Risks Analysis`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"\nInterpretation Guidelines\n"``)`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"========================\n\n"``)`\
\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"1. Overall vs Cause-Specific vs Competing Risks:\n"``)`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"   • Overall Survival: Most clinically relevant for patients\n"``)`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"   • Cause-Specific: Useful for understanding disease-specific effects\n"``)`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"   • Competing Risks: Most appropriate when competing events are common\n\n"``)`\
\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"2. Subdistribution Hazard Ratio Interpretation:\n"``)`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"   • HR > 1: Increased risk of the event of interest\n"``)`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"   • HR < 1: Decreased risk of the event of interest\n"``)`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"   • Accounts for competing events in the calculation\n\n"``)`\
\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"3. Cumulative Incidence Function (CIF):\n"``)`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"   • Probability of experiencing the event by time t\n"``)`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"   • Accounts for competing events\n"``)`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"   • Sum of all CIFs <= 1 (remaining probability is survival)\n\n"``)`\
\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"4. Clinical Decision Making:\n"``)`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"   • Use overall survival for prognosis discussions\n"``)`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"   • Use cause-specific for treatment effect evaluation\n"``)`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"   • Use competing risks for realistic risk prediction\n\n"``)`\
\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"5. Reporting Requirements:\n"``)`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"   • Report number at risk and events for each time point\n"``)`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"   • Include confidence intervals for all estimates\n"``)`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"   • Specify the statistical method used\n"``)`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"   • Justify choice between cause-specific and competing risks\n"``)`

## Integration with jamovi

### Using competingsurvival in jamovi

Step-by-step guide for jamovi users.

\
`# jamovi Integration Guide for Competing Survival`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"Using competingsurvival in jamovi\n"``)`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"=================================\n\n"``)`\
\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"Step-by-Step Instructions:\n\n"``)`\
\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"1. Data Preparation:\n"``)`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"   • Ensure survival time variable (continuous, numeric)\n"``)`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"   • Create outcome variable with 4 levels:\n"``)`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"     - Dead of Disease\n"``)`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"     - Dead of Other Causes\n"``)`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"     - Alive with Disease\n"``)`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"     - Alive without Disease\n"``)`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"   • Prepare explanatory variable (categorical)\n\n"``)`\
\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"2. Access the Function:\n"``)`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"   • Navigate to: jSurvival → Competing Survival\n"``)`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"   • Or use: Analyses → ClinicoPath → jSurvival → Competing Survival\n\n"``)`\
\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"3. Variable Assignment:\n"``)`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"   • Explanatory Variable: Select grouping variable\n"``)`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"   • Overall Time (in months): Select survival time column\n"``)`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"   • Outcome: Select outcome variable\n"``)`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"   • Configure outcome levels:\n"``)`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"     - Dead of Disease: Select appropriate level\n"``)`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"     - Dead of Other: Select appropriate level\n"``)`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"     - Alive w Disease: Select appropriate level\n"``)`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"     - Alive w/o Disease: Select appropriate level\n\n"``)`\
\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"4. Analysis Selection:\n"``)`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"   • Overall: All-cause mortality analysis\n"``)`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"   • Cause Specific: Disease-specific mortality only\n"``)`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"   • Competing Risk: Full competing risks analysis\n\n"``)`\
\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"5. Output Interpretation:\n"``)`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"   • Review analysis summary for methods used\n"``)`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"   • Examine survival table for hazard ratios\n"``)`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"   • For competing risks: review cumulative incidence table\n"``)`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"   • For competing risks: examine competing risks plot\n"``)`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"   • Read clinical interpretation section\n\n"``)`\
\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"6. Troubleshooting:\n"``)`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"   • Ensure no missing values in key variables\n"``)`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"   • Verify outcome variable has exactly 4 levels\n"``)`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"   • Check that follow-up times are positive\n"``)`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"   • Ensure adequate sample sizes per group\n"``)`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"   • Verify appropriate level assignments\n"``)`

## Conclusion

The **competingsurvival** function provides comprehensive tools for
analyzing survival data when multiple competing events can occur. The
choice between overall survival, cause-specific survival, and competing
risks analysis depends on the research question, the proportion of
competing events, and the clinical context.

### Key Takeaways

1.  **Method Selection**: Choose the appropriate analysis type based on
    research objectives and competing event frequency
2.  **Clinical Relevance**: Overall survival is most clinically
    relevant; competing risks provides most realistic probabilities
3.  **Statistical Rigor**: Use Fine-Gray models when competing events
    comprise \>10-20% of total events
4.  **Interpretation**: Subdistribution hazard ratios account for
    competing events in their calculation
5.  **Visualization**: Cumulative incidence plots provide intuitive
    displays of competing risks

### Best Practices

- Always report the proportion of competing events
- Justify the choice of analysis method
- Present confidence intervals for all estimates
- Consider sensitivity analyses using different methods
- Validate findings with clinical domain experts

### Next Steps

- Explore multivariable competing risks models
- Consider time-dependent covariates in competing risks
- Integrate findings with other ClinicoPath survival modules
- Develop prognostic models incorporating competing risks

------------------------------------------------------------------------

*This vignette demonstrates comprehensive competing survival analysis
methodology using the competingsurvival function. Apply these principles
to your own clinical datasets for robust survival analysis accounting
for competing events.*
