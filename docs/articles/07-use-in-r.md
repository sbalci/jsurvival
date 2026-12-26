# Use jSurvival in R

This article shows how to call from R the same analysis you access in
jamovi’s interface. The code on this page runs each time the site is
built.

\
[`library`](https://rdrr.io/r/base/library.html)`(`[`jsurvival`](https://github.com/sbalci/ClinicoPathJamoviModule/)`)`

\
[`data`](https://rdrr.io/r/utils/data.html)`(``"histopathology"``, package ``=`` ``"jsurvival"``)`

\
`dplyr``::`[`glimpse`](https://pillar.r-lib.org/reference/glimpse.html)`(``histopathology``[``, `[`c`](https://rdrr.io/r/base/c.html)`(``"SurgeryDate"``, ``"LastFollowUpDate"``, ``"OverallTime"``, ``"Outcome"``, ``"LVI"``)``]``)`\
`#> Rows: 250`\
`#> Columns: 5`\
`#> $ SurgeryDate      ``<chr>`` "2019.07.08 00:00:00"``, ``"2019.03.18 00:00:00"``, ``"2019.0…`\
`#> $ LastFollowUpDate ``<chr>`` "2019.10.22 00:00:00"``, ``"2019.06.22 00:00:00"``, ``"2019.0…`\
`#> $ OverallTime      ``<dbl>`` 3.5``, ``3.1``, ``3.1``, ``4.9``, ``3.3``, ``9.3``, ``6.3``, ``9.0``, ``5.8``, ``9.9``, ``9.1…`\
`#> $ Outcome          ``<dbl>`` 0``, ``1``, ``1``, ``0``, ``0``, ``0``, ``1``, ``1``, ``1``, ``0``, ``1``, ``1``, ``1``, ``1``, ``1``, ``0``, ``NA``, ``1…`\
`#> $ LVI              ``<chr>`` "Present"``, ``"Absent"``, ``"Absent"``, ``"Present"``, ``"Absent"``, ``"…`

## Run the analysis

The options `dod`, `dooc`, `awd` and `awod` are required arguments. Pass
`NULL` for them unless you use multiple event levels. `outcomeLevel` is
the value of the outcome column that means the event happened. Here
survival time is calculated directly from the two date columns
(`tint = TRUE`, so `elapsedtime` is not needed), and
`showSummaries = TRUE` enables the plain-language summaries alongside
the tables.

\
`overall_survival`` ``<-`` ``jsurvival``::`[`survival`](https://www.serdarbalci.com/jsurvival/reference/survival.md)`(`\
`    data ``=`` ``histopathology``,`\
`    tint ``=`` ``TRUE``,`\
`    dxdate ``=`` ``"SurgeryDate"``,`\
`    fudate ``=`` ``"LastFollowUpDate"``,`\
`    explanatory ``=`` ``"LVI"``,`\
`    outcome ``=`` ``"Outcome"``,`\
`    outcomeLevel ``=`` ``"1"``,`\
`    dod ``=`` ``NULL``,`\
`    dooc ``=`` ``NULL``,`\
`    awd ``=`` ``NULL``,`\
`    awod ``=`` ``NULL``,`\
`    timetypedata ``=`` ``"ymdhms"``,`\
`    timetypeoutput ``=`` ``"months"``,`\
`    showSummaries ``=`` ``TRUE``,`\
`    sc ``=`` ``TRUE``,`\
`    ce ``=`` ``TRUE``,`\
`    ch ``=`` ``TRUE`\
`    ``)`

For a direct comparison with the saved LVI workbook, use
`elapsedtime = "OverallTime"` with `tint = FALSE` and omit both date
arguments. Check the complete records used in each analysis. When
calculating a separate follow-up column with
[`timeinterval()`](https://www.serdarbalci.com/jsurvival/reference/timeinterval.md),
specify `time_basis` and avoid applying a landmark twice.

## Read the results

The returned jamovi results object exposes the same result items as the
GUI. Use `itemNames` to find an item and `asDF` to access a populated
table.

\
`overall_survival``$``itemNames`\
`#>  [1] "cifTable"                          "eventRecodeTable"                 `\
`#>  [3] "eventRecodeInfo"                   "subtitle"                         `\
`#>  [5] "todo"                              "strongWarnings"                   `\
`#>  [7] "warnings"                          "infoMessages"                     `\
`#>  [9] "medianSummary"                     "medianTable"                      `\
`#> [11] "medianSurvivalExplanation"         "coxSummary"                       `\
`#> [13] "coxTable"                          "tCoxtext2"                        `\
`#> [15] "coxRegressionExplanation"          "ageAdjustedCoxHeading"            `\
`#> [17] "ageAdjustedCoxTable"               "ageInteractionTable"              `\
`#> [19] "ageAdjustedInterpretation"         "ageAdjustedExplanation"           `\
`#> [21] "ageTimeScaleTable"                 "ageTimeScaleInterpretation"       `\
`#> [23] "ageStandardizationTable"           "ageStandardizationInterpretation" `\
`#> [25] "ageStratifiedKMPlot"               "adjustedCurvesPlot"               `\
`#> [27] "remarkItems"                       "remarkChecklist"                  `\
`#> [29] "cox_phTable"                       "phInterpretation"                 `\
`#> [31] "plot8"                             "survTableSummary"                 `\
`#> [33] "survTable"                         "survivalTablesExplanation"        `\
`#> [35] "personTimeTable"                   "personTimeSummary"                `\
`#> [37] "personTimeExplanation"             "rmstTable"                        `\
`#> [39] "rmstSummary"                       "rmstExplanation"                  `\
`#> [41] "residualDiagnosticsExplanation"    "residualsTable"                   `\
`#> [43] "export_survival_data"              "survivalExportSummary"            `\
`#> [45] "pairwiseTable"                     "pairwiseSummary"                  `\
`#> [47] "weightedLogRankTable"              "weightedLogRankExplanation"       `\
`#> [49] "plot"                              "plot2"                            `\
`#> [51] "plot3"                             "plot6"                            `\
`#> [53] "survivalPlotsExplanation"          "plot7"                            `\
`#> [55] "residualsPlot"                     "calculatedtime"                   `\
`#> [57] "outcomeredefined"                  "calibrationTable"                 `\
`#> [59] "calibrationGroupTable"             "calibrationPlot"                  `\
`#> [61] "calibrationInterpretation"         "rcsTestTable"                     `\
`#> [63] "rcsPlot"                           "rcsInterpretation"                `\
`#> [65] "bootstrapValidationTable"          "bootstrapValidationExplanation"   `\
`#> [67] "parametricModelComparison"         "parametricModelSummary"           `\
`#> [69] "parametricSurvivalPlot"            "parametricModelsExplanation"      `\
`#> [71] "clinicalGlossaryExplanation"       "clinicalInterpretationExplanation"`\
`#> [73] "copyReadySentencesExplanation"`

\
`overall_survival``$``subtitle`\
`#> Survival Analysis - LVI`

### Median survival

\
`overall_survival``$``medianTable`\
`#> `\
`#>  Median Survival Table: Levels for LVI                                                                             `\
`#>  ───────────────────────────────────────────────────────────────────────────────────────────────────────────────── `\
`#>    Levels     Records    Events    Restricted mean    SE (restricted mean)    Median       Lower        Upper      `\
`#>  ───────────────────────────────────────────────────────────────────────────────────────────────────────────────── `\
`#>    Absent         141        89           27.23696                1.669564    26.000000    18.933333    31.19355   `\
`#>    Present        105        77           14.29975                1.459055     9.290323     8.633333    10.14286   `\
`#>  ───────────────────────────────────────────────────────────────────────────────────────────────────────────────── `\
`#>    Note. Restricted mean: mean survival time up to 58.2258, the longest follow-up in any group. A group`\
`#>    followed for a shorter time is carried forward at its last estimate; the RMST table uses a horizon every`\
`#>    group reaches.`\
`#>    Note. Confidence intervals use the complementary log-log transformation with Greenwood's variance, as in`\
`#>    Single Arm Survival.`

\
`overall_survival``$``medianSummary`\
`#> When LVI is Absent, median survival is 26.0 [18.9 - 31.2, 95% CI] months.`\
`#> When LVI is Present, median survival is 9.3 [8.6 - 10.1, 95% CI] months.`\
`#> The Kaplan-Meier median is the first time at which estimated event-free probability is 50% or lower; if the curve is exactly 50% over an interval, the midpoint of that interval is reported.`\
`#> Because the curve changes in steps, it need not equal exactly 50%; this is a cohort-level estimate, not a prediction that exactly half of individual patients survive beyond that time.`\
`#> Note: Confidence intervals are calculated on the complementary log-log scale (conf.type = 'log-log') using Greenwood's variance estimate, which keeps them inside 0 to 1.`

### Cox regression

\
`overall_survival``$``coxTable`\
`#> `\
`#>  Cox Table- LVI                                                        `\
`#>  ───────────────────────────────────────────────────────────────────── `\
`#>    Explanatory    Levels     N             HR (Univariable)            `\
`#>  ───────────────────────────────────────────────────────────────────── `\
`#>    LVI            Absent     141 (57.3)    -                           `\
`#>                   Present    105 (42.7)    2.55 (1.85-3.52, p<0.001)   `\
`#>  ─────────────────────────────────────────────────────────────────────`

A table can be read as a data frame:

\
`overall_survival``$``coxTable``$``asDF`\
`#>   Explanatory  Levels        all            HR_univariable`\
`#> 1         LVI  Absent 141 (57.3)                         -`\
`#> 2        <NA> Present 105 (42.7) 2.55 (1.85-3.52, p<0.001)`

\
`overall_survival``$``coxSummary`\
`#> For LVI, the Present group had an estimated hazard ratio of 2.55 (1.85-3.52, p<0.001) relative to the reference group (Absent). A hazard ratio is a ratio of instantaneous event rates among those still at risk, not a ratio of cumulative risks, and it assumes the ratio stays constant over follow-up. If the confidence interval includes 1, the data are compatible with no difference in hazard.`\
`#> A hazard ratio greater than 1 indicates a higher event rate than the reference group, and less than 1 a lower event rate. These are unadjusted, univariable associations estimated from observational data: they are not adjusted for confounding, they are not causal effects, and they assume proportional hazards over the follow-up period.`

### Survival at selected times

\
`overall_survival``$``survTable`\
`#> `\
`#>  Survival at Selected Time Points - LVI                                                                                  `\
`#>  ─────────────────────────────────────────────────────────────────────────────────────────────────────────────────────── `\
`#>    Levels     Time (months)    Number at Risk    Events since previous time    Survival     Lower          Upper         `\
`#>  ─────────────────────────────────────────────────────────────────────────────────────────────────────────────────────── `\
`#>    Absent     12                           82                            37     70.86229     62.06169       77.98252     `\
`#>    Absent     36                           21                            41     27.35641     18.67757       36.73674     `\
`#>    Present    12                           17                            64     28.21385     18.78661       38.38136     `\
`#>    Present    36                            4                            10      9.80463      3.76935       19.29892     `\
`#>    Present    60                            0                             3      0.00000              ᵃ              ᵃ   `\
`#>  ─────────────────────────────────────────────────────────────────────────────────────────────────────────────────────── `\
`#>    Note. Cutpoint(s) 60 exceed the observed follow-up in at least one group (longest follow-up per group: Absent =`\
`#>    58.2; Present = 53.5 months) and were omitted for each group whose follow-up ended earlier, unless its curve had`\
`#>    already reached 0%; groups still under follow-up keep them. Kaplan-Meier estimates beyond the last observation`\
`#>    are extrapolation, not estimates, and would be shown with no patients still at risk.`\
`#>    Note. Confidence limits are left blank where the Kaplan-Meier event-free estimate is exactly 0% or 100%. The`\
`#>    Greenwood-based complementary log-log interval degenerates at a probability boundary; the absence of observed`\
`#>    events does not establish zero population risk.`\
`#>    Note. Confidence intervals use the complementary log-log transformation with Greenwood's variance, as in Single`\
`#>    Arm Survival.`\
`#>    ᵃ Not estimable at this time point; see the table note.`

\
`overall_survival``$``survTableSummary`\
`#> When LVI is Absent, 12 month survival is 70.9% [62.1%-78.0%, 95% CI]. For the LVI is Absent group, the estimated probability of surviving beyond 12 months was 70.9% [62.1%-78.0%, 95% CI]. At this time point, 82 subjects were still at risk; 37 events occurred since the previous time point, 37 in total by this time.`\
`#> When LVI is Absent, 36 month survival is 27.4% [18.7%-36.7%, 95% CI]. For the LVI is Absent group, the estimated probability of surviving beyond 36 months was 27.4% [18.7%-36.7%, 95% CI]. At this time point, 21 subjects were still at risk; 41 events occurred since the previous time point, 78 in total by this time.`\
`#> When LVI is Present, 12 month survival is 28.2% [18.8%-38.4%, 95% CI]. For the LVI is Present group, the estimated probability of surviving beyond 12 months was 28.2% [18.8%-38.4%, 95% CI]. At this time point, 17 subjects were still at risk; 64 events occurred since the previous time point, 64 in total by this time.`\
`#> When LVI is Present, 36 month survival is 9.8% [3.8%-19.3%, 95% CI]. For the LVI is Present group, the estimated probability of surviving beyond 36 months was 9.8% [3.8%-19.3%, 95% CI]. At this time point, 4 subjects were still at risk; 10 events occurred since the previous time point, 74 in total by this time.`\
`#> When LVI is Present, 60 month survival is 0.0% [95% CI not estimable]. For the LVI is Present group, the estimated probability of surviving beyond 60 months was 0.0% [95% CI not estimable]. At this time point, 0 subjects were still at risk; 3 events occurred since the previous time point, 77 in total by this time.`\
`#> Note: Confidence intervals for survival probabilities are calculated on the complementary log-log scale (conf.type = 'log-log') using Greenwood's variance estimate, for better performance with censored survival data.`

## Plots

Survival plot:

\
`overall_survival``$``plot`

![](07-use-in-r_files/figure-html/plot-survival-1.png)

Cumulative events:

\
`overall_survival``$``plot2`

![](07-use-in-r_files/figure-html/plot-events-1.png)

Cumulative hazard:

\
`overall_survival``$``plot3`

![](07-use-in-r_files/figure-html/plot-hazard-1.png)

To save a plot as a PNG file:

\
`png_file`` ``<-`` `[`tempfile`](https://rdrr.io/r/base/tempfile.html)`(``fileext ``=`` ``".png"``)`\
`overall_survival``$``plot``$``saveAs``(``png_file``)`\
`#> [1] TRUE`\
[`file.exists`](https://rdrr.io/r/base/files.html)`(``png_file``)`\
`#> [1] TRUE`

## Notes

- Check the event level and use the analysis’s declared time unit for
  all typed time points. If you supply an elapsed-time column, convert
  its values separately before changing the output unit.
- Report the fitted associations with uncertainty and specify the
  cohort, event definition and censoring rule. [Methods and
  reporting](https://www.serdarbalci.com/jsurvival/articles/19-methods-and-reporting.html)
