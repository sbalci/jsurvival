# Person-Time Analysis in jSurvival Module

Open **Single Arm** in the [saved jamovi
examples](https://www.serdarbalci.com/jsurvival/GUI_EXAMPLES.html)
(`singlearm_example.omv`). In these 150 simulated patients, 106
endpoints were observed and 44 patients were right-censored. How often
did events occur during observation, and what was the probability of an
event by 12 months? These two questions use different denominators.

## Reproduce the person-time table

1.  Select the saved analysis. Check that **Time Elapsed** is `time` in
    months. Each patient contributes one observation from the same
    defined origin to their first event or last event-free contact.
2.  For **Outcome**, use `event` with event level `1`. A value of `0`
    means observation ended without a recorded event. Keep unknown
    statuses missing and investigate them separately.
3.  Under **Person-Time Analysis**, select **Person-time metrics**.
    Enter `12, 24, 36` in **Time interval stratification** and `100` in
    **Rate multiplier**.
4.  Look at **Survival Tables**. Its separate time points request
    survival probabilities. The workbook uses the same three numbers for
    both options so you can compare the outputs.

| Months observed | Events | Person-months | Rate per 100 person-months | 95% Poisson interval |
|:---|---:|---:|---:|---:|
| All follow-up | 106 | 2,353.44 | 4.50 | 3.69–5.45 |
| 0 through 12 | 66 | 1,301.99 | 5.07 | 3.92–6.45 |
| After 12 through 24 | 29 | 621.18 | 4.67 | 3.13–6.70 |
| After 24 through 36 | 6 | 265.66 | 2.26 | 0.83–4.92 |
| After 36 | 5 | 164.61 | 3.04 | 0.99–7.09 |

The crude rate is `100 × 106 / 2353.44`, about **4.50 events per 100
person-months**. Sum the four interval counts and exposure times to
recover the overall row. The interval with the most exposure gets the
most weight in the overall rate. An arithmetic average of the four rates
would give equal weight to 1,301.99 and 164.61 person-months.

To check the boundaries, consider a patient with an event at 15 months.
This patient contributes 12 months to the first interval and 3 months
plus one event to the second. An event at exactly 12 months belongs to
the first interval. A patient censored at month 15 contributes the same
observation time and zero events.

The exact Poisson limits describe uncertainty under a count model for
the given exposure. The last interval has just five events. Its wide
interval illustrates why an apparent increase from 2.26 to 3.04 is hard
to interpret. Patients still under observation late in follow-up may
also differ from those present at entry.

## Read both plots at month 12

The Kaplan–Meier plot estimates **55.1% event-free survival** at 12
months. The saved **Cumulative event probability** plot shows the
complement, `1 − 0.551 = 0.449`, or **44.9%**. The estimate uses the
changing risk set at each event time. Simply dividing 66 events by 150
patients gives 44.0% because that calculation ignores the timing of
censoring. The first-interval rate of 5.07 uses accrued person-months
and has no percentage interpretation.

This complement works for the single endpoint in the workbook. If death
from another cause precludes the event of interest, use competing-risk
cumulative incidence to estimate its probability. In Single Arm
competing-risk mode a competing event stops exposure on that date. Only
the event of interest contributes to the cause-specific rate numerator.
[Competing events and cumulative
incidence](https://stat.ethz.ch/R-manual/R-devel/library/survival/doc/compete.pdf)

## Try three changes on a copy

- **Change the multiplier to 1,000.** The overall rate becomes 45.04 per
  1,000 person-months. Event counts, exposure and survival probabilities
  stay the same.
- **Keep only 12 as an interval boundary.** The second interval now
  pools all follow-up after month 12. It contains 40 events and about
  1,051.45 person-months. The survival table keeps its own time points.
- **Use a 12-month landmark.** Begin with the original times. Exactly 73
  patients have observation beyond month 12. Follow-up restarts there,
  and the whole landmark cohort contributes the same 40 subsequent
  events. A survival estimate at 12 months on this new clock concerns
  month 24 from the original origin, conditional on reaching the
  landmark under observation and event-free. Applying the landmark twice
  changes the cohort.

## Check units and unusual values before reporting

The time interval calculator can derive durations from dates. State
whether you used calendar months or standardized months of 30.4375 days.
For existing numeric durations, changing the unit label leaves the
values untouched. Convert the data and interval boundaries together when
changing units.

A zero count with positive exposure gives a zero rate and a positive
upper confidence limit. With zero exposure a rate is undefined. Check
dates, time resolution and the definition of entry if events occur at
time zero. Such events count in the numerator and add no exposure.
Preserve short positive durations when preparing the data.

When comparing groups, report the group-specific event counts, exposure,
units and uncertainty. Crude rates can differ because the age mix or
follow-up patterns differ. The [methods and reporting
guide](https://www.serdarbalci.com/jsurvival/articles/19-methods-and-reporting.md)
shows how to check rate intervals, age standardization and risk sets.
