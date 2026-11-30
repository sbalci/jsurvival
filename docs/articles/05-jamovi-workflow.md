# Using jSurvival in jamovi: Complete Workflow

## Overview

This vignette demonstrates how to use the jSurvival module within jamovi
for survival analysis. The jSurvival module is part of the ClinicoPath
suite and provides an interface for survival analysis without
programming.

## Installation in jamovi

1.  Open jamovi
2.  Click on the **+** button in the top-right corner
3.  Select **jamovi library**
4.  Search for “jsurvival”
5.  Click **Install**

## Data Preparation

### Required Variables

For survival analysis, you need at minimum:

- **Time variable**: Time from start of study to event or censoring
- **Event indicator**: A column recording whether the event occurred.
  Any coding works, because you choose the value that means the event

### Optional Variables

- **Grouping factors**: Categorical variables for group comparisons
- **Continuous predictors**: Variables for cut-point analysis
- **Multiple explanatory variables**: For multivariable analysis

### Example Data Structure

    Patient_ID | Time_months | Death | Treatment | Age | Grade
    1          | 24.5        | 1     | A         | 65  | High
    2          | 36.2        | 0     | B         | 58  | Low
    3          | 12.1        | 1     | A         | 72  | High

## Analysis Workflows

### 1. Single Arm Survival Analysis

**Use case**: Overall survival characteristics of your entire study
population

**Steps**: 1. Navigate to **Survival** → **ClinicoPath Survival** →
**Single Arm Survival** 2. Assign variables: - **Time Elapsed**: Your
time variable - **Outcome**: Your event indicator - **Event Level**:
Select the level that indicates an event (for example “1”) 3. Configure
options: - **Cutpoints** (under Survival Tables): Time points for
survival estimates (e.g., “12, 36, 60” for 1, 3, 5 years) - **Time Type
in Output** (under Advanced Elapsed Time Options): The unit of your time
variable, or the unit for time calculated from dates - **Survival /
cumulative-incidence plot** (under Plots) - **95 percent CI**: Enable
the confidence band - **Risk table**: Show numbers at risk

**Output includes**: - Median survival time with 95% CI - Survival rates
at specified time points - Overall survival curve, if ticked - Natural
language summary, if **Natural language summaries** is ticked

### 2. Survival Analysis (Group Comparisons)

**Use case**: Compare survival between different groups

**Steps**: 1. Navigate to **Survival** → **ClinicoPath Survival** →
**Survival Analysis** 2. Assign variables: - **Time Elapsed**: Your time
variable - **Explanatory Variable**: Grouping variable (e.g., treatment,
stage) - **Outcome**: Your event indicator - **Event Level**: The level
that indicates an event 3. Configure analysis (under Statistical
Analysis): - **Pairwise comparisons**: Tick for all pairs of groups -
**P-value adjustment method**: Method for multiple comparisons -
**Proportional hazards test**: Test and plot; the Cox model always runs
4. Plotting options (under Survival Plots): - **Survival curves**:
Kaplan-Meier plot - **P-values**: Print the log-rank p-value on the
plot - **Risk table**: Show numbers at risk - **Censored points**: Mark
censored observations - **95% confidence intervals**: Display CI bands -
**Plot End Time**: Set maximum time for plot

**Output includes**: - Median survival table - Cox regression hazard
ratios - Survival tables by group - Kaplan-Meier curves by group and the
log-rank p-value, if ticked - Pairwise comparisons, if selected

### 3. Continuous Variable Survival Analysis

**Use case**: Analyze a continuous biomarker on its own scale and, if
needed, derive a candidate cut-off

**Steps**: 1. Navigate to **Survival** → **ClinicoPath Survival** →
**Survival Analysis for Continuous Explanatory Variable** 2. Assign
variables: - **Time Elapsed**: Your time variable - **Continuous
explanatory variable**: Your continuous predictor - **Outcome**: Your
event indicator - **Event level**: The level that indicates an event 3.
Cut-off options (under Finding Cut-off): - **Optimal cut-off**: One
data-derived threshold, by the maximally selected rank statistic -
**Multiple cut-offs**: Two to four thresholds, with **Number of
cut-offs** and **Multiple cut-off method** 4. Configure analysis similar
to group comparisons

**Output includes**: - Cox regression hazard ratio per one-unit increase
in the predictor - Data-derived cut-off, with an **Adjusted p** that
allows for the search over cut-offs - Median survival and survival
tables for the groups it creates - Survival curves for those groups, if
**Survival curves (Kaplan-Meier)** is ticked

A cut-off chosen from the same data overstates the difference between
the groups, so a data-derived cut-off needs validation in independent
data. With several cut-offs chosen from the outcome, no adjusted p-value
exists: the p-value is labeled unadjusted and is not printed on the
plot.

### 4. Multivariable Survival Analysis

**Use case**: Adjust for multiple risk factors simultaneously

**Steps**: 1. Navigate to **Survival** → **ClinicoPath Survival** →
**Multivariable Survival Analysis** 2. Assign variables: - **Time
Elapsed**: Your time variable - **Explanatory Variables**: Categorical
variables - **Continuous Explanatory Variable**: Continuous variables -
**Outcome**: Your event indicator - **Event Level**: The level that
indicates an event 3. Model options: - **Interaction Terms**: Include
interactions if needed

**Output includes**: - Multivariable Cox regression table - Adjusted
hazard ratios with 95% CI - Model fit statistics, which are apparent and
therefore optimistic - Adjusted survival curves, if **Adjusted
probability curve** is ticked

### 5. LASSO Cox Regression

**Use case**: Variable selection and penalized hazard modeling when
there are many candidate predictors relative to events

**Steps**: 1. Navigate to **Survival** → **ClinicoPath Survival** →
**LASSO-Cox Regression** 2. Assign variables: - **Time Elapsed**: Your
strictly positive time variable - **Outcome**: Your event indicator,
plus **Event Level** and **Censored Level** - **Explanatory Variables**:
Candidate clinical or biomarker predictors 3. Configure penalty
options: - **Lambda selection rule**: **1-SE rule** (more parsimonious)
or **Minimum CV error** - **CV folds** and **Random seed** for
reproducible tuning

**Output includes**: - Model summary and selected penalized coefficients
/ hazard ratios (without post-selection CIs) - Cross-validation error
plot, coefficient path plot, and coefficient plot - Apparent
development-sample performance (requires independent external
validation)

### 6. Odds Ratio Analysis

**Use case**: Binary outcome analysis (cohort, cross-sectional, or
case-control studies with a defined outcome window)

**Steps**: 1. Navigate to **Survival** → **General Statistics** → **Odds
Ratio Table and Plot** 2. Assign variables: - **Explanatory Variables**:
risk factors - **Outcome Variable**: the binary outcome - **Positive
Level** and **Negative Level**: name both outcome levels. Any other
outcome levels are excluded, not pooled. 3. Optional: **Firth penalized
logistic regression** (recommended under sparse events or separation);
**Diagnostic Predictor (binary)** with **Predictor Positive Level** and
**Predictor Negative Level** for likelihood ratios and nomogram.

**Output includes**: - Univariable and multivariable odds ratio table -
Forest plot - Optional Fagan nomogram and diagnostic metrics

### 7. Data Preparation Tools

1.  **DateTime Converter** (**Survival** → **Data Preparation** →
    **DateTime Converter**): Parses mixed or non-standard text/numeric
    date strings, inspects parse quality, and outputs standardized dates
    or extracted calendar components (year, month, day, etc.).
2.  **Comprehensive Time Interval Calculator** (**Survival** → **Data
    Preparation** → **Comprehensive Time Interval Calculator**):
    Computes follow-up durations from **Start Date Variable** and **End
    Date Variable** in days, weeks, months, or years, with selectable
    **Time basis** (calendar intervals vs. standardized fixed
    durations).
3.  **Outcome Organizer** (**Survival** → **Data Preparation** →
    **Outcome Organizer**): Recodes vital status and
    recurrence/progression columns into OS, CSS, Competing Risks
    (`Censored`/`Event`/`Competing` hand-off), RFS, PFS, DFS, TTP, or
    multi-state outcomes, with optional administrative censoring and
    patient-level event hierarchy.

## Interpretation Guidelines

### Kaplan-Meier Curves

- **Steep drops**: High event rate at specific times
- **Flat portions**: Low event rate (check numbers at risk before
  interpreting a flat tail as long-term cure)
- **Wide confidence intervals**: High uncertainty due to small sample
  size or few events
- **Crossing curves**: Proportional hazards assumption may be violated

### Statistical Tests

- **Log-rank test**: Compares overall survival distributions
- **Small p-value (e.g., p \< 0.05)**: Evidence against equal survival
  under the test’s assumptions (not the probability that chance caused
  the result, and not a measure of clinical importance; always report
  the effect size and 95% CI)
- **Hazard Ratio \> 1**: Higher instantaneous event rate than the
  reference group
- **Hazard Ratio \< 1**: Lower instantaneous event rate than the
  reference group
- A hazard ratio is an association; it does not show that the variable
  causes the difference

### Clinical Interpretation

- **Median survival**: Time by which half of the subjects have had the
  event
- **5-year survival rate**: Percentage alive at 5 years
- **Confidence intervals**: Uncertainty range around estimates
- **Numbers at risk**: Sample size remaining at each time point

## Best Practices

### Data Quality

1.  **Check for data completeness**: Missing time or event data
2.  **Validate event coding**: Ensure consistent coding, and confirm the
    Event Level you selected
3.  **Review follow-up times**: Check for unrealistic or negative times
4.  **Assess censoring pattern**: High censoring rates may bias results

### Analysis Considerations

1.  **Sample size**: Plan for the number of candidate parameters, event
    frequency and intended precision; ten events per parameter does not
    establish adequacy
2.  **Proportional hazards**: Check assumption using Schoenfeld
    residuals
3.  **Multiple comparisons**: Adjust p-values when testing multiple
    groups
4.  **Clinical relevance**: Statistical significance vs. clinical
    importance

### Reporting

1.  **Reporting**: CONSORT for randomized trials, STROBE for
    observational cohorts, REMARK for tumor marker studies
2.  **Number at risk tables**: Always include in survival plots
3.  **Confidence intervals**: Report alongside point estimates
4.  **Effect sizes**: Focus on hazard ratios and median survival
    differences

## Troubleshooting

### Common Issues

- **“No events observed”**: Check event coding and follow-up time
- **“Convergence failed”**: May indicate separation or small sample size
- **“Proportional hazards violated”**: Consider stratified Cox model
- **Missing survival curves**: Check variable assignments and data types

### Getting Help

- **Documentation**: Visit [jSurvival
  website](https://www.serdarbalci.com/jsurvival/)
- **Issues**: Report bugs at [GitHub
  Issues](https://github.com/sbalci/ClinicoPathJamoviModule/issues/)
- **Contact**: <serdarbalci@serdarbalci.com>

## Further Reading

- [Survival Analysis in R
  Tutorial](https://www.emilyzabor.com/survival-data-analysis-in-r/)
- [ClinicoPath
  Documentation](https://www.serdarbalci.com/ClinicoPathJamoviModule/)
- [jamovi User Guide](https://www.jamovi.org/user-manual.html)
