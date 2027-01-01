# Clinical Research Examples with jSurvival

## Overview

This vignette provides practical examples of using jSurvival for common
clinical research scenarios. Each example demonstrates a workflow from
data preparation to interpretation of results. The data are simulated by
the code shown here, so the code runs as written, and the simulated data
are not meant to show any real effect. In your own data, columns can be
passed as names, as below, or as quoted text.

## Example 1: Cancer Treatment Comparison Study

### Background

A clinical trial comparing two cancer treatments (Treatment A
vs. Treatment B) with overall survival as the primary endpoint.

### Research Question

Is there a significant difference in overall survival between Treatment
A and Treatment B?

### Data Structure

``` r

# Example data structure
library(jsurvival)
set.seed(1)
cancer_data <- data.frame(
  PatientID = 1:200,
  Treatment = rep(c("Treatment A", "Treatment B"), each = 100),
  OS_months = c(rnorm(100, 24, 8), rnorm(100, 30, 10)),
  Death = rbinom(200, 1, 0.6),
  Age = rnorm(200, 65, 10),
  Stage = sample(c("I", "II", "III", "IV"), 200, replace = TRUE),
  ECOG = sample(0:2, 200, replace = TRUE)
)
```

### Analysis Steps

#### Step 1: Single Arm Analysis (Overall Population)

``` r

# First, examine overall survival characteristics
singlearm_result <- singlearm(
  data = cancer_data,
  elapsedtime = OS_months,
  outcome = Death,
  outcomeLevel = "1",
  dod = NULL, dooc = NULL, awd = NULL, awod = NULL,
  cutp = "12, 24, 36",
  timetypeoutput = "months"
)
```

**Interpretation**: - Median overall survival for the entire cohort - 1,
2, and 3-year survival rates - 95% confidence intervals for all
estimates

#### Step 2: Treatment Comparison

``` r

# Compare survival between treatments
survival_result <- survival(
  data = cancer_data,
  elapsedtime = OS_months,
  outcome = Death,
  outcomeLevel = "1",
  dod = NULL, dooc = NULL, awd = NULL, awod = NULL,
  explanatory = Treatment,
  analysistype = "overall",
  ph_cox = TRUE,   # also test the proportional hazards assumption
  sc = TRUE,       # draw the Kaplan-Meier plot
  ci95 = TRUE,
  risktable = TRUE
)
```

**Key Outputs**: - Log-rank test p-value for treatment difference -
Hazard ratio comparing Treatment B vs. Treatment A - Kaplan-Meier curves
with risk tables - Median survival times by treatment group

#### Step 3: Multivariable Analysis

``` r

# Adjust for potential confounders
multi_result <- multisurvival(
  data = cancer_data,
  elapsedtime = OS_months,
  outcome = Death,
  outcomeLevel = "1",
  dod = NULL, dooc = NULL, awd = NULL, awod = NULL,
  explanatory = c("Treatment", "Stage", "ECOG"),
  contexpl = "Age"
)
```

**Interpretation**: - Adjusted hazard ratio for the treatment-group
comparison - Factors associated with the outcome after adjustment -
Model fit statistics (concordance index, an apparent value that is
optimistic)

### Clinical Interpretation

**If HR = 0.75 (95% CI: 0.60-0.95), p = 0.02**: - Treatment B is
associated with a 25% lower hazard of death compared to Treatment A -
This result is statistically significant - The confidence interval
excludes 1.0, consistent with a lower hazard under the new treatment
(assuming a randomized or otherwise unconfounded design)

## Example 2: Biomarker Cut-point Analysis

### Background

Investigating whether a continuous biomarker is associated with patient
outcomes and deriving a candidate threshold.

### Research Question

What cut-point for Biomarker X best separates overall survival in this
dataset, and does it hold in independent data?

### Analysis Workflow

#### Step 1: Continuous Variable Analysis

``` r

# Simulated data for this example
biomarker_data <- data.frame(
  OS_months = rexp(150, rate = 1 / 30),
  Death = rbinom(150, 1, 0.6),
  Biomarker_X = rlnorm(150, meanlog = 2.5, sdlog = 0.5)
)

# Find a data-derived cut-point for the biomarker
biomarker_result <- survivalcont(
  data = biomarker_data,
  elapsedtime = OS_months,
  outcome = Death,
  outcomeLevel = "1",
  dod = NULL, dooc = NULL, awd = NULL, awod = NULL,
  contexpl = Biomarker_X,
  findcut = TRUE,
  cutp = "12, 36, 60"
)
```

**Outputs**: - Data-derived cut-point value, with an adjusted p-value
that allows for the search over cut-points - Hazard ratio per one-unit
increase in the biomarker - Median survival and survival rates for the
high and low groups

#### Step 2: Report the cut-off, and validate it elsewhere

``` r

# Validation data must be independent: patients who played no part in choosing the
# cut-point. Testing the cut-point in the data that chose it confirms it by construction.
validation_data <- data.frame(
  OS_months = rexp(120, rate = 1 / 30),
  Death = rbinom(120, 1, 0.6),
  Biomarker_X = rlnorm(120, meanlog = 2.5, sdlog = 0.5)
)
# Freeze the exact discovery cutoff, including its equality convention.
discovery_cutoff <- biomarker_result$rescutTable$asDF$cutpoint[1]
stopifnot(length(discovery_cutoff) == 1L, is.finite(discovery_cutoff))
validation_data$Biomarker_High <- ifelse(
  validation_data$Biomarker_X > discovery_cutoff, "High", "Low")

validation_result <- survival(
  data = validation_data,
  elapsedtime = OS_months,
  outcome = Death,
  outcomeLevel = "1",
  dod = NULL, dooc = NULL, awd = NULL, awod = NULL,
  explanatory = Biomarker_High,
  ph_cox = TRUE
)
```

### Clinical Translation

**If optimal cut-point = 15.2 ng/mL, HR = 2.1 (95% CI: 1.4-3.2)**: -
Patients with biomarker \>15.2 ng/mL have 2.1 times the fitted hazard
compared with those at or below 15.2 in this hypothetical grouped
analysis. This group contrast differs from the HR per one-unit biomarker
increase; a discovery-cohort group HR is optimistic. - Validate the
threshold in an independent cohort before any clinical use - This is an
association, not a causal effect

## Example 3: Time-to-Event Analysis with Competing Risks

### Background

Studying cancer-specific mortality while accounting for deaths from
other causes.

### Research Question

How does the cumulative incidence of cancer death differ by treatment
group when other deaths can occur?

### Analysis Approach

``` r

# Simulated data for this example
competing_data <- data.frame(
  OS_months = rexp(200, rate = 1 / 30),
  Treatment = sample(c("Treatment A", "Treatment B"), 200, replace = TRUE),
  death_cause = sample(c("Alive", "Cancer", "Other"), 200, replace = TRUE, prob = c(0.4, 0.4, 0.2))
)
competing_data$Death_cancer <- as.numeric(competing_data$death_cause == "Cancer")
competing_data$Death_other <- as.numeric(competing_data$death_cause == "Other")

# For separate cause-specific Cox models, define two binary outcomes.
# Death_cancer: 1 = cancer death, 0 = alive or other death
# Death_other: 1 = other death, 0 = alive or cancer death

# Cox hazard of cancer death, treating other deaths as censored
cancer_specific <- survival(
  data = competing_data,
  elapsedtime = OS_months,
  outcome = Death_cancer,
  outcomeLevel = "1",
  dod = NULL, dooc = NULL, awd = NULL, awod = NULL,
  explanatory = Treatment,
  analysistype = "overall",
  ph_cox = TRUE
)

# Cox hazard of other-cause death, treating cancer deaths as censored
other_cause <- survival(
  data = competing_data,
  elapsedtime = OS_months,
  outcome = Death_other,
  outcomeLevel = "1",
  dod = NULL, dooc = NULL, awd = NULL, awod = NULL,
  explanatory = Treatment,
  analysistype = "overall",
  ph_cox = TRUE
)

# Cumulative incidence uses one outcome column and preserves both death categories.
event_probabilities <- survival(
  data = competing_data,
  elapsedtime = "OS_months",
  outcome = "death_cause",
  outcomeLevel = NULL,
  dod = "Cancer", dooc = "Other", awd = NULL, awod = "Alive",
  explanatory = "Treatment",
  multievent = TRUE, analysistype = "compete",
  cutp = "12, 24", timetypeoutput = "months", cif_all_causes = TRUE
)
event_probabilities$cifTable$asDF
```

Use the cumulative incidence table for probabilities at 12 and 24
months. The cause-specific Cox models describe instantaneous hazards
among patients still event-free. Multivariable Survival’s Fine–Gray
model uses the subdistribution hazard for covariate associations with
the cumulative incidence of the event of interest.

## Example 4: Landmark Analysis

### Background

Addressing guarantee-time bias when analyzing post-treatment biomarkers
or response markers.

### Research Question

Does tumor response at 3 months predict long-term survival?

### Analysis Strategy

``` r

# Simulated landmark data. Response is known at month 3 only for eligible patients.
set.seed(28)
original_data <- data.frame(
  OS_months = rexp(200, rate = 1 / 30),
  Death = rbinom(200, 1, 0.6)
)
eligible <- original_data$OS_months > 3
original_data$Response_3month <- NA_character_
original_data$Response_3month[eligible] <- sample(
  c("Responder", "Non-responder"), sum(eligible), replace = TRUE
)

# jsurvival applies the landmark itself: pass the ORIGINAL time column. It keeps
# patients still under observation after 3 months and restarts the clock there.
landmark_result <- survival(
  data = original_data, elapsedtime = OS_months,
  outcome = Death, outcomeLevel = "1",
  dod = NULL, dooc = NULL, awd = NULL, awod = NULL,
  explanatory = Response_3month,
  uselandmark = TRUE, landmark = 3
)
```

**Key Points**: - Only includes patients with follow-up time longer than
the landmark; a patient whose time equals the landmark exactly is
excluded - Do not shift the time column yourself as well, or time is
shifted twice - Classify response using information available by month
3. The comparison applies to patients who are event-free and still under
observation beyond that date. - Report exclusions and the distribution
of the response marker among the eligible patients.

## Example 5: Dose-Response Analysis

### Background

Evaluating survival outcomes across different dose levels of a
treatment.

### Research Question

Is there a dose-response relationship for treatment efficacy?

### Analysis Steps

#### Step 1: Categorical Dose Analysis

``` r

# Simulated data for this example
dose_data <- data.frame(
  OS_months = rexp(240, rate = 1 / 30),
  Death = rbinom(240, 1, 0.6),
  Dose_category = factor(sample(c("Low", "Medium", "High"), 240, replace = TRUE),
                         levels = c("Low", "Medium", "High"))
)

# Treat dose as categorical variable
dose_categorical <- survival(
  data = dose_data,
  elapsedtime = OS_months,
  outcome = Death,
  outcomeLevel = "1",
  dod = NULL, dooc = NULL, awd = NULL, awod = NULL,
  explanatory = Dose_category,  # Low, Medium, High
  pw = TRUE,
  padjustmethod = "holm"
)
```

#### Step 2: Trend Analysis

``` r

# Test for linear trend across dose levels
# Create ordinal dose variable (1, 2, 3)
dose_data$Dose_ordinal <- as.numeric(factor(dose_data$Dose_category, 
                                           levels = c("Low", "Medium", "High")))

trend_result <- multisurvival(
  data = dose_data,
  elapsedtime = OS_months,
  outcome = Death,
  outcomeLevel = "1",
  dod = NULL, dooc = NULL, awd = NULL, awod = NULL,
  contexpl = "Dose_ordinal"
)
```

**Interpretation**: - Test for overall dose effect (3-group
comparison) - Test for linear trend: the ordinal dose goes in
**Continuous Explanatory Variable**, because
[`survival()`](https://www.serdarbalci.com/jsurvival/reference/survival.md)
treats a numeric explanatory variable as categorical - HR per dose level

## Example 6: Survival after propensity-score matching

Matching defines a new comparison cohort. A matched analysis needs to
retain pair or set identifiers, review balance of measured baseline
variables and account for dependence within matched sets. The ordinary
jsurvival group comparison uses independent observations. Fit the
matched analysis with a method that supports the study’s matching
design, such as a Cox model with variance clustered by matched set for
appropriate matching designs. Report the population represented by the
matches and consider residual confounding. [Survival analysis after
propensity-score matching](https://doi.org/10.1002/sim.5984)

## Reporting Guidelines

### Essential Elements

1.  **Study Design**: Clearly describe cohort and follow-up
2.  **Sample Size**: Total patients, events, median follow-up
3.  **Statistical Methods**: Analysis approach and software used
4.  **Results Presentation**:
    - Median survival with 95% CI
    - Hazard ratios with 95% CI
    - P-values and statistical tests used
    - Kaplan-Meier curves with risk tables

### Example Results Section

> “Among \[N\] patients (Treatment A: n=\[n\], Treatment B: n=\[n\]),
> there were \[events\] deaths during a median follow-up of \[time\]
> months (IQR: \[Q1\]-\[Q3\]). Median overall survival was \[median\]
> months (95% CI: \[lower\]-\[upper\]) for Treatment A versus \[median\]
> months (95% CI: \[lower\]-\[upper\]) for Treatment B. Treatment B was
> associated with a \[percent\]% \[lower or higher\] hazard of death
> compared to Treatment A (HR=\[HR\], 95% CI: \[lower\]-\[upper\],
> p=\[p\]). The 2-year survival rates were \[rate\]% (95% CI:
> \[lower\]-\[upper\]%) and \[rate\]% (95% CI: \[lower\]-\[upper\]%) for
> Treatment A and B, respectively.”

### Figure Legends

> “Figure 1. Kaplan-Meier survival curves comparing Treatment A versus
> Treatment B. The table below shows the number of patients at risk at
> each time point. P-value from log-rank test. HR: hazard ratio, CI:
> confidence interval.”

## Common Pitfalls and Solutions

### Pitfall 1: Immortal Time Bias

**Problem**: Including post-baseline events as baseline predictors
**Solution**: Use landmark analysis, or time-dependent covariates
(outside jSurvival)

### Pitfall 2: Multiple Testing

**Problem**: Testing multiple endpoints without adjustment **Solution**:
Use appropriate p-value correction methods

### Pitfall 3: Proportional Hazards Violation

**Problem**: HR changes over time **Solution**: For a categorical
adjustment covariate whose effect is not of primary interest, stratify
the Cox model on it. Stratifying on the focal exposure removes its
hazard ratio from the model; for a focal exposure, report restricted
mean survival time (RMST), time-specific survival probabilities, or fit
time-varying effects outside jsurvival.

### Pitfall 4: Insufficient Follow-up

**Problem**: High censoring rates affect reliability **Solution**:
Report median follow-up and censoring patterns

## Example 7: Binary Outcome Odds Ratio Analysis

### Background

For a binary endpoint observed for every patient, such as nodal
involvement at surgery, logistic regression estimates odds ratios. If
the outcome is defined by a fixed follow-up horizon, verify whether
every patient was followed through that horizon or had the event
earlier.

The **Odds Ratios: postoperative pathology and diagnostic coding**
workbook shows a fitted model and diagnostic metrics for a separate
test. The R example below simulates its own binary data and fits the
same type of model. [Saved jamovi
examples](https://www.serdarbalci.com/jsurvival/GUI_EXAMPLES.html)

``` r

set.seed(92)
pathology <- data.frame(
  age = runif(240, 40, 80),
  tumor_size = runif(240, 5, 60),
  grade = factor(sample(c("Low", "High"), 240, replace = TRUE))
)
log_odds <- with(pathology, -1.8 + .02 * (age - 60) +
                   .04 * (tumor_size - 30) + .9 * (grade == "High"))
pathology$nodal_status <- factor(
  ifelse(rbinom(nrow(pathology), 1, plogis(log_odds)) == 1, "Positive", "Negative")
)
or_result <- jsurvival::oddsratio(
  data = pathology,
  explanatory = c("age", "tumor_size", "grade"),
  outcome = "nodal_status",
  outcomeLevel = "Positive",
  outcomeNegativeLevel = "Negative",
  predictorLevel = NULL,
  predictorNegativeLevel = NULL
)
#> Registered S3 method overwritten by 'riskRegression':
#>   method        from 
#>   nobs.multinom broom
or_result$fittedTable$asDF
#>       variable     level outcome_negative outcome_positive    uni_or uni_lower
#> "1"        age Mean (SD)      60.6 (11.6)      61.6 (11.8) 1.0079039 0.9831663
#> "2" tumor_size Mean (SD)      29.1 (15.9)      37.8 (16.3) 1.0341102 1.0153120
#> "3"      grade      High        73 (64.0)        41 (36.0)        NA        NA
#> "4"       <NA>       Low       105 (83.3)        21 (16.7) 0.3560976 0.1917326
#>     uni_upper        uni_p  multi_or multi_lower multi_upper      multi_p
#> "1" 1.0336623 0.5363835714 1.0105755   0.9844456    1.037852 0.4333440610
#> "2" 1.0541639 0.0004420534 1.0393968   1.0195423    1.060826 0.0001276264
#> "3"        NA           NA        NA          NA          NA           NA
#> "4" 0.6456495 0.0008199881 0.3021091   0.1569072    0.564112 0.0002328157
```

**Key Points**: - Always specify both `outcomeLevel` (positive event)
and `outcomeNegativeLevel` (reference); any additional outcome
categories are excluded rather than silently pooled. - Enable **Firth
penalized logistic regression** (`usePenalized = TRUE`) when sparse
cells or separation occur.

## Conclusion

These examples show how jSurvival applies to common clinical research
questions. The key to successful survival analysis is:

1.  **Clear research questions** with appropriate study design
2.  **Careful data preparation** and quality control
3.  **Appropriate statistical methods** for the research context
4.  **Complete reporting** following established guidelines
5.  **Clinical interpretation** that considers both statistical and
    practical significance

For additional support and examples, visit the [jSurvival
website](https://www.serdarbalci.com/jsurvival/) and [ClinicoPath
documentation](https://www.serdarbalci.com/ClinicoPathJamoviModule/).
