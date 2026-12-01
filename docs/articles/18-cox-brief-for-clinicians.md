# Cox Regression, Briefly: A Clinician’s Guide

## What is Cox Regression?

- Purpose: Compare the hazard of an event between groups while adjusting
  for multiple factors (age, stage, etc.).
- Output: Hazard Ratio (HR). HR \< 1 means a lower hazard; HR \> 1 means
  a higher hazard. The HR is an association, not proof of a causal
  effect.

## When to Use

- You need an adjusted comparison (beyond KM/log‑rank).
- You have multiple prognostic variables to consider.
- Time-to-event outcome (survival, progression, recurrence).

## How to Read Results

- HR and 95% CI: Magnitude and uncertainty of effect.
- p‑value: Evidence against “no effect”, but prioritize effect size and
  CI.
- Example from the `histopathology` data, adjusted for perineural
  invasion and age: lymphovascular invasion present against absent, HR =
  2.50 (95% CI 1.81 to 3.45, p \< 0.001), so about 2.5 times the hazard
  of death at any given time.

## Key Assumption: Proportional Hazards (PH)

- Meaning: The HR between groups is roughly constant over time.
- Check: Schoenfeld residual plots/tests in jSurvival (Proportional
  hazards assumption option).
- If PH is doubtful for a categorical adjustment variable,
  stratification allows it to have different baseline hazards across
  levels. If PH is doubtful for the comparison of interest, consider a
  time-specific survival contrast, a common-horizon RMST contrast, or a
  model with a time-varying HR.

## Practical Tips

- Coding: Set the Event Level to the event value. Check nonnegative
  times and consistent units. Review events at time zero; LASSO Cox
  requires strictly positive times, while the standard survival analyses
  can retain zero-time events with a disclosure.
- Collinearity: Avoid highly correlated predictors; check their
  correlation before modeling.
- Sample size: Count all candidate parameters, including factor levels,
  spline terms and interactions. A fixed ten-events rule does not
  establish adequacy; use context-specific planning ([Riley et al.,
  2020](https://www.bmj.com/content/368/bmj.m441.short)).

An HR describes relative instantaneous hazard, not a risk ratio or the
probability of an event by a specified time. In a Fine-Gray model,
report a **subdistribution** HR and use cumulative incidence for event
probabilities. An interaction main effect is conditional on the
reference or zero value of the other interacting predictor. Interaction
forest plots show those conditioning values and flag zero values outside
the observed range. An interaction row is a ratio of hazard ratios, not
a within-subgroup HR. Retain the caption when exporting or reporting the
figure.

## Reporting Checklist

- Outcome and time unit (e.g., OS in months); event definition.
- HR, 95% CI, and p‑value for main effect(s).
- Variables adjusted for (age, grade, stage, etc.).
- PH assessment result (e.g., global test p‑value; any violations
  noted).
- Clinical interpretation (effect size relevance, context, safety).

## In jamovi (jSurvival)

- **Survival \> ClinicoPath Survival \> Multivariable Survival
  Analysis**.
- Assign Time Elapsed, Outcome and Event Level; add Explanatory
  Variables and Continuous Explanatory Variable.
- Under **Plots**, tick **Proportional hazards assumption** for the test
  and Schoenfeld plots.
