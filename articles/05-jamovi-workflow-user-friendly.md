# A Step-by-Step Guide to Survival Analysis in jamovi with jSurvival

## Introduction

Open **Survival Analysis: groups and age adjustment** from **☰ → Open →
Data Library → jsurvival**, or download the workbook. It contains 150
simulated patients and a saved group comparison with age adjustment,
proportional-hazards diagnostics, and restricted mean survival time
(RMST) at 24 months. Select the result to see the saved settings. Save a
copy before adding analyses or changing options. [Saved jamovi
examples](https://www.serdarbalci.com/jsurvival/GUI_EXAMPLES.html)

Here we compare survival between the two illustrative groups and then
fit an adjusted Cox model.

## Step 1: Data Preparation

Each row represents one simulated patient.

- `time` is the follow-up from the time origin to the event or
  censoring, in months.
- `event` uses `1` for an observed event and `0` for right censoring.
- `group` has illustrative Control and Treatment levels.
- `age` is measured in years, `stage` has levels I–III, and `marker` is
  a simulated score.

## Step 2: Single-Arm Survival Analysis

First estimate event-free survival for the whole cohort. This is called
a “single-arm” survival analysis.

1.  Go to **Survival \> ClinicoPath Survival \> Single Arm Survival**.
2.  Move `time` into **Time Elapsed** and keep months as the output
    unit.
3.  Move `event` into **Outcome**.
4.  Select `1` for **Event Level**.
5.  Open **Plots** and tick **Survival / cumulative-incidence plot**.

**Interpretation:**

Read the Kaplan-Meier curve and its numbers at risk. If the curve
reaches 50%, the median summarizes the time scale of the endpoint. You
can also inspect the saved **Single Arm Survival: Kaplan-Meier and
person-time** workbook.

At month 12, estimated survival is 55.1%. The second plot gives its
complement, 44.9%. Dividing the 66 observed events by 150 ignores
censoring before month 12. A different calculation divides 66 by
1,301.99 person-months to give a rate of 5.07 per 100 person-months.

On a copy, set a 12-month landmark using the original times. Check that
73 people remain and 40 events occur after the landmark. Times at or
before month 12 are excluded. A new time of 12 months now refers to
month 24 from entry.

## Step 3: Comparing the Treatment Groups

1.  Select the saved **Survival Analysis** result. It assigns `group` to
    **Explanatory Variable** and uses the same time and event settings.
2.  Under **Survival Plots**, inspect **Survival curves**, **P-values**
    and **Risk table**.
3.  Review the prespecified 24-month RMST. RMST is the area under the
    survival curve up to the horizon. The between-group difference is
    measured in months; use a shared horizon supported by follow-up in
    both groups.
4.  Subtract Treatment (11.47) from Control (16.08). The estimated
    difference in event-free time through month 24 is 4.61 months. These
    are unadjusted areas. The saved age-adjusted curves come from a
    separate Cox model.

**Interpretation:**

- **The plot** shows estimated survival by group. Compare curves over
  periods with adequate numbers at risk.
- **The p-value:** With **P-values** ticked, the log-rank p-value is
  printed on the plot. A small p-value is evidence against equal
  survival under the test assumptions. Report the estimate and its
  uncertainty; the p-value does not establish treatment benefit or the
  size of a difference.
- **Median Survival:** Compare the median survival times for the two
  groups. How big is the difference? Is it clinically meaningful?

#### Interpretation (example wording)

Fill in the values from your own output:

- Median survival was \[median 1\] months (95% CI \[lower, upper\]) in
  Control and \[median 2\] months (95% CI \[lower, upper\]) in
  Treatment. The log-rank p-value was \[p\]. State when a median or
  confidence limit is unreached.

## Step 4: Adjusting for Other Factors (Multivariable Analysis)

A multivariable Cox regression compares group hazards conditional on the
covariates in the model. Clinical studies should choose adjustment
variables based on the design and a prespecified analysis plan.

1.  Go to **Survival \> ClinicoPath Survival \> Multivariable Survival
    Analysis**.
2.  Set **Time Elapsed**, **Outcome** and **Event Level** as before.
3.  Put `group` and `stage` in **Explanatory Variables**, and `age` and
    `marker` in **Continuous Explanatory Variable**. This is the setup
    in **Multivariable Survival: categorical and continuous
    predictors**.

**Interpretation:**

The main output of the Cox regression is the **Hazard Ratio (HR)**.

- **Group hazard ratio** compares Treatment with Control. Confirm the
  reference in the table. The hazard ratio describes a conditional
  association in these simulated observations.
- **Other covariates** have separate hazard ratios. For example, the age
  hazard ratio is per one-year increase, and each stage is compared with
  the reference stage.

For another check, open **Continuous Marker Survival: exploratory
cut-off**. The hazard ratio of 1.86 uses the original marker per
one-unit increase. Read the note below the residuals. With the cut-off
active the diagnostic tables refer to the grouped model. On a copy,
disable the cut-off and compare the residuals. Use the continuous
estimate as the starting point for interpretation.

#### Interpretation (Cox model)

- Treatment versus Control had an HR of \[HR\] (95% CI \[lower,
  upper\]), adjusted for age, stage and marker. An HR of 1.25 means a
  25% higher instantaneous hazard at a given time under proportional
  hazards.

## Step 5: Checking the Proportional Hazards Assumption

The Cox regression model has an important assumption called the
**proportional hazards assumption**. This means that the fitted hazard
ratio for a covariate comparison is assumed to stay constant over time.
If this assumption is violated, the results of the Cox regression may
not be reliable.

The jSurvival module provides a check of this assumption.

1.  In **Multivariable Survival Analysis**, open **Plots** and tick
    **Proportional hazards assumption**; it reports the test and draws
    the Schoenfeld plots. (In Survival Analysis the same option is
    labeled **Proportional hazards test**.)

**Interpretation:**

Inspect the smoothed Schoenfeld residual curve and its uncertainty,
along with the test. A systematic time trend suggests a changing hazard
ratio. For a group comparison with nonproportional hazards, report a
supported time-specific survival or RMST contrast. Stratifying on
another categorical covariate can account for different baseline hazards
across its levels.

## Conclusion

This guide has walked you through a complete survival analysis workflow,
from a simple single-arm analysis to a multivariable Cox regression
model. By following these steps, you can use the jSurvival module in
jamovi to analyze your own data and answer important clinical research
questions.

**Remember:**

- Always start with simple analyses and then move to more complex
  models.
- Always check the assumptions of your statistical models.
- Always think about the clinical significance of your results, not just
  the statistical significance.

### Common Pitfalls

- Confounding: Apparent group differences may be explained by age,
  stage, or other factors. Adjust with Cox regression; adjustment covers
  only the factors you measured.
- Proportional hazards: Check assumptions; if violated, consider
  stratification or RMST (or time-varying effects outside jSurvival).
- Data preparation: Validate event coding and time derivations when
  using dates.
