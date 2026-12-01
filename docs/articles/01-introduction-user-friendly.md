# A Clinician's Guide to Survival Analysis with jSurvival in jamovi

## Introduction

Welcome to the jSurvival module in jamovi! This guide is designed for
clinicians and researchers who are new to survival analysis. We will
walk you through the essential concepts of survival analysis and show
you how to use the jSurvival module to analyze your own data, without
needing to write any code.

**What is Survival Analysis?**

In clinical research, we often want to know how long it takes for a
specific event to happen. This event could be anything from the
recurrence of a tumor to the time until a patient is discharged from the
hospital. Survival analysis is a set of statistical methods used to
analyze this “time-to-event” data.

**Learning Objectives:**

By the end of this guide, you will be able to:

- Understand the basic concepts of survival analysis, such as
  “time-to-event” and “censoring.”
- Perform a simple survival analysis using the jSurvival module in
  jamovi.
- Interpret the results of a Kaplan-Meier survival curve.
- Understand what a p-value means in the context of comparing survival
  between groups.

### Getting Started: Your Data

To perform a survival analysis, you need two key pieces of information
for each patient:

1.  **Time:** The duration of follow-up for each patient. This could be
    in days, months, or years.
2.  **Event:** Whether the event of interest occurred during the
    follow-up time. Record it in one column with a verified event value
    and a right-censoring value. Select the event value and review all
    remaining levels before fitting.

#### What is “Censoring”?

In many clinical studies, we don’t get to observe the event for every
patient. This can happen for several reasons:

- The study ends before the event has occurred for all patients.
- A patient is lost to follow-up. When an event prevents the endpoint
  from occurring, such as death from another cause before cancer death,
  treat it according to the competing-risk estimand. [Cumulative
  incidence
  guide](https://www.serdarbalci.com/jsurvival/articles/15-competing-survival-user-friendly.html)

When observation ends while a patient is known to be event-free, their
time is censored. Kaplan-Meier inference assumes non-informative
censoring for the population being estimated. Loss to follow-up related
to prognosis can violate that assumption. Unknown vital status or a
missing death date must not automatically be recoded as alive.

## Performing a Survival Analysis in jamovi

Use the histopathology example to compare overall survival by
lymphovascular invasion (LVI). It contains synthetic observations. The
teaching workbook **Survival Analysis: groups and age adjustment** uses
the same steps with `time`, `event` and `group` in a different synthetic
cohort. [Saved jamovi
examples](https://www.serdarbalci.com/jsurvival/GUI_EXAMPLES.html)

**Step 1: Open the jSurvival Module**

1.  Open your data in jamovi.
2.  In the **Analyses** tab, click **Survival**, then choose **Survival
    Analysis** under *ClinicoPath Survival*.

**Step 2: Assign Your Variables**

Now, you will see the user interface for the survival analysis. You need
to tell jamovi which columns in your data correspond to the time and
event variables.

1.  Assign `OverallTime` to **Time Elapsed** and keep months as the
    output unit.
2.  Assign `Outcome` to **Outcome** and select `1` as the **Event
    Level**.
3.  Assign `LVI` to **Explanatory Variable**.
4.  Open **Survival Plots**, then tick **Survival curves**, **P-values**
    and **Censored points**.

**Step 3: Interpret the Results**

Once you have assigned your variables, jamovi generates the results
without a Run button. The key components of the output are the
Kaplan-Meier plot, the median survival table and the log-rank test
printed on the plot.

### The Kaplan-Meier Plot

The Kaplan-Meier plot is a graph that shows the probability of survival
over time.

- The **y-axis** shows the probability of survival (from 0 to 1, or 0%
  to 100%).
- The **x-axis** shows the time.
- You will see a separate line for each of your groups.

**How to Read the Plot:**

- Before the first event, survival is 100%. Recorded events at time zero
  can cause an immediate drop and need source review.
- As time goes on, the lines on the plot will go down as more patients
  experience the event.
- If one line is consistently above another, it means that group has a
  better survival probability.
- The small vertical ticks on the lines represent the “censored”
  patients.

#### Interpretation (example wording)

These numbers come from the `histopathology` example data, with
OverallTime as Time Elapsed, Outcome as Outcome, Event Level 1, and
lymphovascular invasion (LVI) as the Explanatory Variable:

- Median survival was 26.0 months (95% CI 18.9 to 31.2) without LVI and
  9.3 months (95% CI 8.6 to 10.1) with LVI.
- The log-rank p-value was below 0.001, providing evidence against equal
  survival under the test’s assumptions.
- These results demonstrate reporting in synthetic data. For a clinical
  study, interpret the size and uncertainty of the observed association
  in the context of the study design.

### Statistical Significance: The Log-Rank Test

The Kaplan-Meier plot gives you a visual representation of the survival
difference between your groups. But is this difference “statistically
significant”? To answer this, we use the **log-rank test**.

The log-rank test gives you a **p-value**, which appears on the plot
when **P-values** is ticked.

- **A small p-value (typically less than 0.05)** means that a test
  statistic at least this extreme would be unusual under equal survival
  and the test assumptions. It is not the probability that chance caused
  the observed difference or that the null hypothesis is true.
- **A large p-value (greater than 0.05)** suggests that there is not
  enough evidence to say that there is a difference in survival between
  the groups.

## Conclusion

Congratulations! You have now learned the basics of survival analysis
and how to perform a simple analysis using the jSurvival module in
jamovi.

**Key Takeaways:**

- Survival analysis is used to study “time-to-event” data.
- The Kaplan-Meier plot is the standard way to display survival data.
- The log-rank test tells you if the difference in survival between
  groups is statistically significant.

This guide has only scratched the surface of what you can do with the
jSurvival module. As you become more comfortable with the basics, you
can explore the other features of the module to perform more advanced
analyses.

### Common Pitfalls

- Event coding mismatches: Confirm that the Event Level you chose is the
  event.
- Time unit confusion: Keep a consistent unit (months or days) across
  variables and reports.
- Negative/implausible times: When deriving time from dates, check for
  errors and remove impossible values.
- Small groups: For multi-group comparisons, ensure adequate sample
  sizes per group before relying on p‑values.
