# Comparing Survival Outcomes Between Groups: A Clinician's Guide

Open `survival_example.omv` in the [saved jamovi
examples](https://www.serdarbalci.com/jsurvival/GUI_EXAMPLES.html). The
labels *Control* and *Treatment* identify two groups of simulated
patients. Use their results to answer three questions.

- How many patients remain event-free at a specified time?
- How much event-free time does each group accumulate in the first two
  years?
- How does the instantaneous event hazard compare between groups?

## Check the comparison

Select the saved **Survival Analysis**. The **Time Elapsed** variable is
`time` in months, **Outcome** is `event` with `1` selected, and
**Explanatory Variable** is `group`. A zero marks right-censoring.
Verify that **Age Variable** is `age` in years. Leave age adjustment
enabled so you can compare both Cox estimates.

| Group     | Patients | Events | Censored | Median event-free time (months) |
|:----------|---------:|-------:|---------:|--------------------------------:|
| Control   |       83 |     54 |       29 |                           19.01 |
| Treatment |       67 |     52 |       15 |                            9.74 |

The event counts are close, yet the groups differ in size and time under
observation. Read the Kaplan–Meier curves together with their confidence
bands, censor marks and risk table. A censor mark indicates the end of
observation without a recorded endpoint. Interpretation requires that
those censored are representative of those still at risk with respect to
subsequent event times, within the groups or covariates used in the
analysis.

## Read the curves at a common time

On a copy, enter `12, 24, 36` as the survival table time points. Check
the estimates against the number at risk just before each month.

| Month | Control event-free | Control at risk | Treatment event-free | Treatment at risk |
|---:|---:|---:|---:|---:|
| 12 | 67.0% | 49 | 40.1% | 24 |
| 24 | 39.1% | 21 | 20.5% | 10 |
| 36 | 27.8% | 10 | 17.6% | 5 |

At month 12, the unadjusted difference is about **27 percentage points**
in favour of Control. By month 36 just five Treatment patients remain at
risk. A visually flat tail may reflect few opportunities to observe
another event. Choose the reporting time in advance and include
uncertainty.

## Compare average event-free months

Find **Restricted Mean Survival Time** and confirm that **RMST Time
Horizon** is `24`. The area under each Kaplan–Meier curve through month
24 estimates the mean time spent event-free in those two years.

| Group     | RMST (months) | 95% confidence interval (months) |
|:----------|--------------:|---------------------------------:|
| Control   |         16.08 |                      14.14–18.02 |
| Treatment |         11.47 |                       9.49–13.46 |

Subtracting Treatment from Control gives **4.61 months**. The two
intervals refer to the separate means. Quantifying uncertainty in their
difference requires a confidence interval for the contrast itself.

The **Restricted mean** column beside the medians uses the longest
observed follow-up in either group. It carries forward the last estimate
for a group whose observations end earlier. For this comparison, use the
separate RMST table with the shared 24-month horizon. Changing the
horizon to 12 on a copy changes the areas, while the original medians
stay the same. [Restricted means in survival
summaries](https://stat.ethz.ch/R-manual/R-devel/library/survival/html/print.survfit.html)

## Compare hazards and check the assumption

The unadjusted Cox hazard ratio for Treatment relative to Control is
**1.58** (95% CI 1.07–2.32). Under proportional hazards, this
corresponds to an estimated 58% higher instantaneous event hazard among
patients still event-free. To describe absolute probabilities at 12
months, use the survival table above.

1.  Inspect the saved **Log-log plot**. Roughly parallel traces over
    times with adequate observations are consistent with proportional
    hazards. Look for systematic changes in separation and compare them
    with the risk table.
2.  Read **Proportional hazards assumption** alongside the plot. A test
    for a time trend in the scaled Schoenfeld residuals can miss
    departures, particularly in small risk sets. If hazards vary
    materially, report time-specific estimates and a prespecified RMST
    contrast. [Proportional hazards
    diagnostics](https://stat.ethz.ch/R-manual/R-devel/library/survival/html/cox.zph.html)
3.  In **Age-Adjusted Cox Regression**, the Treatment hazard ratio is
    **1.57** (95% CI 1.07–2.31) at the same baseline age. The adjusted
    curves average predictions over a common patient population. Similar
    crude and adjusted estimates cannot establish that all important
    confounders are accounted for.

These invented data demonstrate associations. To judge clinical
importance in a study, specify the endpoint, time horizon and difference
patients would consider meaningful, then compare that difference with
the estimate and its uncertainty. A p-value alone cannot establish a
treatment benefit.

## Try a three-group comparison

On a copy, replace `group` with `stage` and inspect the unadjusted
results. Select **Weighted log-rank tests**. The first row gives the
standard global log-rank test, with p about 0.27 for stages I, II and
III. Other weights change the emphasis across event times. Choose the
test before examining the results.

Select **Pairwise comparisons** and retain the Holm adjustment. There
are three comparisons, with adjusted p-values of about 0.66 for I versus
II, 0.47 for I versus III and 0.40 for II versus III. These data leave
uncertainty about the stage differences. Demonstrating equivalence would
require a prespecified margin and suitable analysis.

## Check a second workbook

Open `histopathologySurvival.omv` and identify the reference level for
lymphovascular invasion (LVI). Complete data for the selected variables
are available for 246 records. The median is 26.0 months with LVI absent
and 9.3 months with LVI present. The unadjusted hazard ratio for present
versus absent is 2.55 (95% CI 1.85–3.51). Report the reference level
alongside the estimate so readers can tell which direction the
comparison takes.
