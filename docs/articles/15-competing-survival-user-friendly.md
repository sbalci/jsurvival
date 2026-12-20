# Understanding Competing Risks in Survival Analysis: A Simple Guide

## Introduction

In survival analysis, we are often interested in a single event, such as
death from a specific disease. However, in the real world, patients can
experience other events that “compete” with the event of interest. For
example, a patient with cancer could die from heart disease before they
die from the cancer. This is what we call a **competing risk**.

When competing risks are present, standard survival analysis methods
(like the Kaplan-Meier method) can be misleading. In the jSurvival
module, this is a mode of Single Arm Survival and Survival Analysis.

**Learning Objectives:**

By the end of this guide, you will be able to:

- Understand what a competing risk is and why it’s important.
- Perform a competing risks analysis using the jSurvival module in
  jamovi.
- Interpret a cumulative incidence plot.

## Why Do We Need a Special Analysis for Competing Risks?

Suppose we study deaths from breast cancer and treat deaths from other
causes as censored in Kaplan-Meier. One minus that estimate is a net,
cause-specific quantity; it is not the probability of breast-cancer
death in a population where other deaths also occur. Cumulative
incidence estimates that probability using all event types.
Cause-specific Cox models can still address associations with
cause-specific hazard; that is a different question from absolute event
probability. See the survival authors’ [competing-risk
guide](https://stat.ethz.ch/R-manual/R-devel/library/survival/doc/compete.pdf).

Competing risks analysis solves this problem by estimating the
probability of each event type, allowing for the others. In the
`melanoma` data set of the R package, death from melanoma by 1825 days
is 22.4% by cumulative incidence and 23.1% by one minus Kaplan-Meier;
the gap grows as competing events become more common.

## Performing a Competing Risks Analysis in jamovi

Let’s walk through an example. We have a dataset of patients with
prostate cancer, and we are interested in the time to death from
prostate cancer. However, many of the patients in our study are elderly
and may die from other causes.

**Step 1: Your Data**

For a competing risks analysis, your outcome variable needs to have at
least three levels:

1.  “No Event” (the patient was event-free at the end of verified
    follow-up).
2.  The event of interest (e.g., “Death from Prostate Cancer”).
3.  The competing event(s) (e.g., “Death from Other Causes”).

**Step 2: Set up the Analysis**

To see the whole cohort, with the cumulative incidence plot:

1.  Go to **Survival \> ClinicoPath Survival \> Single Arm Survival**.
2.  Assign **Time Elapsed** and **Outcome**.
3.  Open **Analysis with Multiple Outcomes** and tick **Multiple event
    levels**.
4.  Assign each outcome value to **Dead of Disease**, **Dead of Other
    Causes**, **Alive with Disease**, or **Alive without Disease**.
5.  Set **Survival type** to **Competing Risks**.
6.  Open **Plots** and tick **Survival / cumulative-incidence plot**. A
    table of event-free, event-of-interest and competing-event estimates
    at your **Cutpoints** appears at the top of the results.

To compare groups:

1.  Go to **Survival \> ClinicoPath Survival \> Survival Analysis**.
2.  Assign **Time Elapsed**, **Outcome** and **Explanatory Variable**,
    which this analysis requires.
3.  Open **Analysis with Multiple Outcomes** and tick **Multiple event
    analysis**.
4.  Assign each outcome value to **Dead of Disease**, **Dead of Other
    Causes**, **Alive with Disease**, or **Alive without Disease**.
5.  Set **Analysis type** to **Competing Risks**.
6.  Open **Observed-Time Competing Risks** and verify **All event types
    at selected times** is ticked (on by default) to display the
    group-specific cumulative incidence table across your **Cutpoints**.

Survival Analysis reports the time when cumulative incidence of the
event of interest reaches 50%, if reached before the final observation,
and displays Gray’s test as a note under the median table. At your
selected cutpoints, the optional Aalen–Johansen table gives cumulative
incidence for the event of interest and the competing event. Standard
Kaplan-Meier curve plots and Cox models are deliberately skipped in
competing-risks mode because they treat competing events as censored;
for a cumulative incidence plot of the whole cohort use **Single Arm
Survival**, and for multivariable regression on cumulative incidence use
**Multivariable Survival Analysis** (which fits a Fine-Gray
subdistribution hazard model).

To practice event coding, open **Outcome Organizer: overall survival and
competing-risk coding** in the Data Library. Use its exported outcome
for **Outcome** and `followup` for **Time Elapsed**, in months. In
multiple-event mode, map **Event** to **Dead of Disease**, **Competing**
to **Dead of Other Causes**, and **Censored** to one alive slot. The
example’s overall-survival export counts both causes of death as events.
[Saved jamovi
examples](https://www.serdarbalci.com/jsurvival/GUI_EXAMPLES.html)

## Step 3: Interpret the Results

The main outputs of a competing risks analysis are the **cumulative
incidence function (CIF) plot** in Single Arm Survival and the
cumulative incidence table in both analyses.

**How to Read the CIF Plot:**

- The y-axis shows the **cumulative incidence**, which is the
  probability that an event has occurred by a certain time.
- The x-axis shows the time.
- You will see a separate curve for each event type.

#### Interpretation (example wording)

From the `melanoma` data set in the R package (Time Elapsed in days):

- By 1825 days (5 years), cumulative incidence was 22.4% (95% CI 16.9 to
  28.3) for death from melanoma and 4.4% (95% CI 2.2 to 7.9) for death
  from other causes.
- The cumulative incidence of death from melanoma was 17.0% for sex = 0
  and 31.0% for sex = 1 (Gray’s test p = 0.016). This is an association,
  not a causal effect.
- Report both cumulative incidences rather than a single Kaplan-Meier
  estimate.

For example, the curve for “Death from Prostate Cancer” will show you
the probability of a patient dying from prostate cancer by a certain
time, taking into account that they could have died from other causes.

**Key Differences from a Kaplan-Meier Plot:**

- In a Kaplan-Meier plot, the curve goes down, showing the probability
  of *survival*.
- In a CIF plot, the curves go up, showing the probability of an
  *event*.

## Conclusion

Competing risks are a common issue in clinical research, especially when
studying elderly populations or diseases with multiple causes of death.
The jSurvival module estimates the probability of your event of interest
while allowing for the competing events.

**Key Takeaways:**

- Use a competing risks analysis when patients can experience events
  that prevent the event of interest from occurring.
- The cumulative incidence function (CIF) plot is the main tool for
  visualizing the results of a competing risks analysis.
- A CIF plot shows the probability of an event occurring over time,
  accounting for competing risks.

### Common Pitfalls

- One minus cause-specific Kaplan-Meier is not cumulative incidence when
  competing events occur. Select the estimand before choosing a curve or
  regression model.
- Ordinary loss to follow-up must still satisfy the censoring
  assumptions of the competing-risk estimator; identifying competing
  events does not solve informative censoring.
- Outcome labeling: Ensure outcome levels are clearly mapped (no event,
  event of interest, competing event\[s\]).
- Interpretation: CIF curves go up (probability of event), unlike KM
  curves which go down (probability of survival).
