Clinician Quickstart for jSurvival Vignettes
===========================================

Audience: Statistics‑naive clinicians (pathology/oncology) using jamovi.

Recommended learning path
-------------------------
- Getting started: 01-introduction-user-friendly.Rmd
- One complete workflow: 05-jamovi-workflow-user-friendly.Rmd
- Comparing groups: 14-comparing-survival-user-friendly.Rmd
- Competing risks: 15-competing-survival-user-friendly.Rmd
- Cox regression, briefly: 18-cox-brief-for-clinicians.Rmd
- Methods, estimands and reporting (with executable arithmetic checks): 19-methods-and-reporting.Rmd

Open a saved analysis from **☰ → Open → Data Library → jsurvival**, then select
it to inspect the variables and options. See the workbook notes for coding and
exercises. Eleven workbooks cover fifteen analyses. Start with Single Arm
for risk sets and person-time, then compare the grouped 24-month RMST and
the continuous marker model with and without its exploratory split.
[Saved analyses](https://www.serdarbalci.com/jsurvival/GUI_EXAMPLES.html)

What you’ll learn
-----------------
- Basic concepts: time-to-event, censoring, Kaplan–Meier (KM) plots
- Group comparisons: log-rank p-values, median survival, pairwise tests
- Competing risks: when and how to use CIF plots
- Cox models: hazard ratios, assumptions, and simple checks

Pick the right analysis (all 9 tools in jsurvival)
--------------------------------------------------
- Single-arm KM (`singlearm`): Describe overall survival or competing-risk CIF for one cohort
- Comparing survival (`survival`): Compare groups (KM, log-rank, Cox, RMST, person-time, age adjustment, RCS, calibration, parametric)
- Continuous biomarker (`survivalcont`): Model a continuous predictor on its own scale and explore cut-offs
- Multivariable Cox / Fine-Gray (`multisurvival`): Adjust for multiple factors, interactions, strata, and adjusted survival curves
- Penalized Cox (`lassocox`): High-dimensional variable selection via L1-penalized Cox regression
- Binary outcomes (`oddsratio`): Odds ratios, forest plot, Firth logistic regression, an ordinary logistic prediction nomogram, and separate binary test metrics
- Data preparation (`datetimeconverter`, `timeinterval`, `outcomeorganizer`): Clean dates, calculate follow-up intervals, and recode survival or competing-risk outcomes

Key terms (plain language)
--------------------------
- Time-to-event: Follow-up time until an outcome (or last contact)
- Censoring: Patient didn’t have the event during observed follow-up
- Kaplan–Meier curve: Probability of remaining event-free over time
- Log-rank test: Tests the hypothesis of equal survival across groups
- Median survival: Time where estimated survival crosses 50%, using the midpoint if it plateaus at exactly 50% before dropping further
- Hazard ratio (HR): Ratio of hazards at any moment (HR < 1 is a lower hazard); an association, not a cause
- Proportional hazards: HR stays roughly constant over time
- Cumulative incidence (CIF): Probability an event has happened by a time accounting for competing risks

Common pitfalls to avoid
------------------------
- Mismatched coding: Confirm that the Event Level you selected is the event
- Time unit confusion: Keep time in consistent units (months/days)
- Missing dates: Check for impossible/negative times when deriving time
- Multiple groups: Use pairwise comparisons after overall log-rank
- Non-PH in Cox: Check assumptions; consider stratification or alternatives
- Unknown vital status: Do not infer alive from a missing death date
- Selected cutoffs: Low includes equality; High is strictly greater than the exact cutoff
- LASSO: Cross-validation tunes lambda; the reported C-index is apparent performance

jamovi navigation (at a glance)
-------------------------------
- One group: Survival > ClinicoPath Survival > Single Arm Survival
- Comparing groups: Survival > ClinicoPath Survival > Survival Analysis
- Competing risks: Single Arm Survival or Survival Analysis, under Analysis with Multiple Outcomes
- Cox model and proportional hazards check: Survival > ClinicoPath Survival > Multivariable Survival Analysis

Release interpretation
----------------------
- Survival Analysis adjusted curves use the table's fitted model, preserving baseline
  and age-group strata and stopping at the shortest observed stratum follow-up.
- Multivariable Survival withholds pooled cross-stratum risk scores when stratification
  is enabled because baseline hazards differ across strata.
- Retain the interaction forest caption and conditioning labels with exported figures;
  interaction coefficients are ratios of hazard ratios, not subgroup HRs.
- C-index values have no universal clinical-use grades. Assess calibration, uncertainty,
  case mix and independent validation as well as discrimination.
- Maintainers: see `../RELEASE_CHECKLIST.md` before library submission.
