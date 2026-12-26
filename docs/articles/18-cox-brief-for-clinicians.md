# Cox Regression, Briefly: A Clinician’s Guide

## What does a Cox model estimate?

A Cox model compares the instantaneous rate of an event among people
still at risk. A hazard ratio (HR) above 1 indicates a higher hazard for
the specified contrast. An HR below 1 indicates a lower hazard. The
comparison holds the other model terms fixed. It cannot by itself tell a
patient the probability of having the event by a given date or establish
causality.

## Read a fitted model in jamovi

Open **☰ → Open → Data Library → jsurvival → Multivariable Survival:
categorical and continuous predictors**. The workbook has 150 simulated
postoperative patients, with 106 observed endpoints and 44
right-censored observations. To rebuild the analysis, choose **Survival
→ ClinicoPath Survival → Multivariable Survival Analysis**.

1.  Assign `time` (months) to **Time Elapsed**, `event` to **Outcome**
    and `1` to **Event Level**. In these data `0` indicates
    right-censoring.
2.  Put `group` and `stage` in **Explanatory Variables**. Check the
    reference levels, Control and stage I. Add `age` and `marker` under
    **Continuous Explanatory Variable**. Each age increment is one year.
3.  Find the adjusted HR for `marker` in the table and forest plot. At
    the same age, stage and group, a one-unit higher marker score is
    associated with **2.09 times the hazard** (95% CI 1.71 to 2.55).
4.  On a copy, remove `age`, `group` and `stage`. The marker-only HR is
    about **1.86**. Check that both models used the same 150 people. The
    two estimates answer different questions, and their difference alone
    cannot establish confounding.

The marker contrast depends on the unit. For the same linear effect, the
HR for half a unit is approximately `sqrt(2.09)`, or 1.45. Compute
contrasts from the unrounded coefficient when reporting. If a ratio or
confidence limit falls outside the numeric range, check the recorded
units and choose a more useful increment. The Wald test can still be
computed from a finite coefficient and standard error on the log scale.
A genuinely aliased term requires checking the model design.

## Check the assumptions

Under **Plots**, select **Proportional hazards assumption**. A constant
HR over follow-up is the proportional hazards assumption. Look for
systematic time trends in the Schoenfeld residual plots. In the adjusted
example the global test gives $`\chi^2(5) = 4.75`$, $`p = 0.447`$. This
provides little evidence against proportional hazards, but does not
establish that they hold. Also check the assumed shape of continuous
predictors on the log-hazard scale and whether censoring could depend on
unmeasured prognosis.

If a categorical adjustment variable needs a different baseline hazard
at each level, consider **Stratification Variables → Variable
stratification**. Move that variable out of the predictors and into the
stratification field. The model then estimates no single HR for that
variable. jsurvival clears pooled risk scores and risk groups when you
switch to stratification. If the HR of primary interest changes over
time, consider a time-varying HR or compare survival probabilities or
restricted mean survival times at a prespecified common horizon.

## Before reporting

- Define the event, time origin, units and censoring rule. Check
  zero-time events against the data source. Standard Cox analysis can
  retain them with a disclosure. LASSO Cox requires strictly positive
  times.
- Use predictors available at the prediction time. Keep the outcome and
  observed follow-up out of both predictors and strata. Check for
  renamed copies and derived variables that would reveal the endpoint.
- Report the number analyzed, exclusions, events, adjustment variables,
  reference categories, HRs, confidence intervals and PH assessment. A
  confidence interval including 1 does not demonstrate equivalence.
- Count candidate parameters, including indicator columns, splines and
  interactions. Use [context-specific sample size planning for
  prediction models](https://www.bmj.com/content/368/bmj.m441).
- With interactions, read each main effect at the other predictor’s
  reference or zero value. An interaction HR is a ratio of HRs. Retain
  the forest caption showing conditioning values and any extrapolation.
- For Fine–Gray models, label the estimate a **subdistribution HR**. Use
  cumulative incidence to describe event probabilities in the presence
  of competing events.
