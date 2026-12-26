# Understanding Competing Risks in Survival Analysis: A Simple Guide

## Follow one patient through two analyses

In jamovi, open **Data Library → jsurvival → Outcome Organizer: overall
survival and competing-risk coding**. Save a working copy of
`outcomeorganizer_example.omv`. The 150 records are synthetic. Select
each of the two saved analyses to see how the same four status levels
become two different outcomes.

Find **SIM001**. At 3.844 months this patient died of a cause other than
the disease under study. For overall survival this is a death. For the
probability of death from the disease, the other death is a **competing
event**. It rules out a later death from the disease. In both analyses
the recorded time stays 3.844 months.

| Status at last observation | Records | Overall survival | Disease-death cumulative incidence |
|----|---:|----|----|
| DOD, death from disease | 82 | Event | Event of interest |
| DOOC, death from another cause | 24 | Event | Competing event |
| AWD or AWOD, alive with or without disease | 44 | Censored | Censored |

Check that the overall-survival export has **106 deaths** and that the
competing-risk export separates **82 events** and **24 competing
events**. The 44 censored observations contribute follow-up until their
last verified observation. A missing status needs review before either
analysis.

## Choose the question

**What proportion will have died from this disease by a stated time?**
Use the cumulative incidence function (CIF). The Aalen–Johansen
estimator accounts for the other causes of death. Raw counts such as
82/150 summarize all recorded follow-up and do not estimate a fixed-time
probability when follow-up differs.

**How quickly are disease deaths occurring among patients still alive?**
This is a cause-specific hazard question. A cause-specific Cox analysis
ends each patient’s risk period at death from another cause. Taking one
minus a Kaplan–Meier estimate with those deaths censored gives a
different quantity from observed-world cumulative incidence. The
[survival package
guide](https://stat.ethz.ch/R-manual/R-devel/library/survival/doc/compete.pdf)
explains how the risk sets enter these calculations.

## Calculate cumulative incidence in jamovi

The saved analyses in Outcome Organizer prepare the columns. Add a new
analysis on your copy to fit the curves.

1.  Open **Survival → ClinicoPath Survival → Single Arm Survival**.
2.  Assign `followup` to **Time Elapsed** and the original `status` to
    **Outcome**. Set **Time type in output** to months. The elapsed
    times already use months.
3.  Under **Analysis with Multiple Outcomes**, select **Multiple event
    levels**. Assign DOD to **Dead of Disease**, DOOC to **Dead of Other
    Causes**, AWD to **Alive with Disease** and AWOD to **Alive without
    Disease**.
4.  Set **Survival type** to **Competing Risks**. Enter `12, 24, 36` as
    **Cutpoints**. In **Observed-Time Competing Risks**, enable **All
    event types at selected times** and **Follow-up support counts**.
5.  Under **Plots**, select **Survival / cumulative-incidence plot**.
    Check the recode counts against the table above before reading the
    curves.

To use the exported competing-risk column instead, assign **Event** to
the target death, **Competing** to the other death and **Censored** to
one alive slot. Leave the other alive slot empty. Keep the exported
labels intact. The binary overall-survival column combines the two
causes and cannot recover their separate probabilities.

## Read the table and plot together

At each supported time, find the event-free probability and the two
cumulative incidences. Their sum should equal 100% up to rounding. Each
cumulative incidence can increase or stay flat. Compare the estimates
with the number still at risk just before the time point. Event and
censor counts include observations through that time. A flat tail with
few people still observed gives limited evidence about later outcomes.
At 0% or 100%, the table leaves the confidence limits blank.

For a group comparison, use **Survival Analysis** and add the
categorical **Explanatory Variable**. Under **Analysis with Multiple
Outcomes**, select **Multiple event analysis** and set **Analysis type**
to **Competing Risks**. Use the same status mapping and time units.
**Gray’s test** compares the target cumulative incidence curves across
groups over follow-up. Its p-value does not test only the difference at
a chosen cutpoint.

The median in this mode is the time when the target CIF first reaches
50%. It may never reach that level. If the curve first crosses 50% at
the final observed time and only one target event caused the jump,
jsurvival withholds the median. Several events at the same final visit
can support a median. Report the probabilities and their intervals at
prespecified times even when a median is unavailable.

For covariate adjustment, **Multivariable Survival Analysis** offers
Fine–Gray regression in competing-risk mode. Its subdistribution hazard
ratio describes an association with the cumulative incidence process.
Report absolute probabilities at relevant times separately.

## Check the results with the melanoma dataset

This separate example uses the 205 records in the R package’s
[`melanoma`
dataset](https://stat.ethz.ch/R-manual/R-devel/library/boot/html/melanoma.html).
Follow-up is in **days**. The raw status codes are 1 for melanoma death,
2 for alive at last contact and 3 for death from another cause. The code
below uses a single alive category because the dataset does not
distinguish disease status among those alive. The slot supplies a
censoring code only.

\
[`data`](https://rdrr.io/r/utils/data.html)`(``"melanoma"``, package ``=`` ``"jsurvival"``)`\
`melanoma``$``status_label`` ``<-`` `[`factor`](https://rdrr.io/r/base/factor.html)`(`\
`  ``melanoma``$``status``, levels ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``2``, ``1``, ``3``)``,`\
`  labels ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``"Alive"``, ``"Melanoma death"``, ``"Other death"``)`\
`)`\
`result`` ``<-`` ``jsurvival``::`[`singlearm`](https://www.serdarbalci.com/jsurvival/reference/singlearm.md)`(`\
`  data ``=`` ``melanoma``, elapsedtime ``=`` ``"time"``, outcome ``=`` ``"status_label"``,`\
`  outcomeLevel ``=`` ``NULL``, multievent ``=`` ``TRUE``, analysistype ``=`` ``"compete"``,`\
`  dod ``=`` ``"Melanoma death"``, dooc ``=`` ``"Other death"``, awd ``=`` ``NULL``, awod ``=`` ``"Alive"``,`\
`  timetypeoutput ``=`` ``"days"``, cutp ``=`` ``"1825"``,`\
`  cif_all_causes ``=`` ``TRUE``, show_followup_support ``=`` ``TRUE`\
`)`\
`result``$``cifTable``$``asDF`

At day 1,825, the estimated probability of melanoma death was **22.4%**
(pointwise 95% CI 16.9% to 28.3%). The probability of death from another
cause was **4.4%** (2.2% to 7.9%). The remaining **73.2%** was the
estimated probability of being alive. Using one minus Kaplan–Meier with
other deaths censored gives 23.1% for melanoma death.

To reproduce an unadjusted comparison by the dataset’s `sex` code, keep
both causes and set the censoring code to 2. In the labels returned by
`cmprsk`, the first number is the group and the second number is the
cause.

\
`by_sex`` ``<-`` `[`with`](https://rdrr.io/r/base/with.html)`(``melanoma``, ``cmprsk``::`[`cuminc`](https://rdrr.io/pkg/cmprsk/man/cuminc.html)`(``time``, ``status``, group ``=`` ``sex``, cencode ``=`` ``2``)``)`\
`cmprsk``::`[`timepoints`](https://rdrr.io/pkg/cmprsk/man/timepoints.html)`(``by_sex``, times ``=`` ``1825``)``$``est``[`[`c`](https://rdrr.io/r/base/c.html)`(``"0 1"``, ``"1 1"``)``, , drop ``=`` ``FALSE``]`\
`by_sex``$``Tests``[``"1"``, ``"pv"``]`

The melanoma CIF at day 1,825 was 17.0% for code 0 (female) and 31.0%
for code 1 (male). Gray’s test for melanoma death over follow-up gave p
= 0.016. Differences in case mix or follow-up can affect this
comparison. Accounting for competing deaths still requires appropriate
assumptions about loss to follow-up.

[Open the index of saved jamovi
examples](https://www.serdarbalci.com/jsurvival/GUI_EXAMPLES.html)
