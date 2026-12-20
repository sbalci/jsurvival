# Data Preparation for Survival Analysis

## Overview

Proper data preparation is crucial for reliable survival analysis. This
vignette provides guidance on preparing data for use with jSurvival,
covering common data issues and their solutions.

Use one row per independent patient for the survival analyses in this
module. Define the endpoint, time origin, ascertainment rules and
censoring date before recoding. Repeated visits, recurrent events and
delayed entry need methods designed for those data. The examples below
are instructional code; most chunks are not executed during site builds.

## Essential Data Components

### Required Variables

Every survival analysis requires at minimum:

1.  **Time variable**: Time from study entry to event or censoring
2.  **Event indicator**: A column recording whether the event occurred;
    you select the value that means the event as the Event Level

### Optional Variables

- **Grouping factors**: For comparing survival between groups
- **Continuous predictors**: For cut-point analysis or multivariable
  models
- **Date variables**: For calculating time intervals
- **Stratification variables**: For adjusted analyses

## Time Variable Preparation

### Cleaning Date Columns First: the DateTime Converter

Before any interval can be calculated the dates have to parse, and in
real clinical exports they often do not: Excel serial numbers,
`dd/mm/yyyy` mixed with `mm/dd/yyyy`, free-text entries, and stray
blanks. `datetimeconverter` (**Survival → Data Preparation → DateTime
Converter**) exists for this step and reports what it could and could
not parse rather than silently dropping rows.

\
[`library`](https://rdrr.io/r/base/library.html)`(`[`jsurvival`](https://github.com/sbalci/ClinicoPathJamoviModule/)`)`\
\
`visits`` ``<-`` `[`data.frame`](https://rdrr.io/r/base/data.frame.html)`(`\
`  id ``=`` ``1``:``6``,`\
`  visit ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``"2024-01-15 09:30:00"``, ``"2024-03-02 14:05:10"``, ``"2024-06-30 23:59:59"``,`\
`            ``"2024-11-05 08:00:00"``, ``"2025-02-28 12:15:00"``, ``"not a date"``)`\
`)`\
\
`converted`` ``<-`` `[`datetimeconverter`](https://www.serdarbalci.com/jsurvival/reference/datetimeconverter.md)`(`\
`  data            ``=`` ``visits``,`\
`  datetime_var    ``=`` ``"visit"``,`\
`  datetime_format ``=`` ``"ymdhms"``,   ``# or "auto" to let it detect`\
`  extract_year    ``=`` ``TRUE``,`\
`  extract_month   ``=`` ``TRUE``,`\
`  extract_quarter ``=`` ``TRUE``,`\
`  extract_dayname ``=`` ``TRUE``,`\
`  show_quality_metrics ``=`` ``TRUE`\
`)`

The Quality Assessment panel on that example reports **6 observations, 5
successfully parsed (83.33%), 1 failed**, with the range 2024-01-15 to
2025-02-28 (410.1 days). The failing row is listed by row number in the
preview table rather than quietly becoming `NA`. This matters, because a
date that fails to parse becomes a dropped case in every downstream
survival model.

#### Formats

`datetime_format` accepts `auto`, `excel_serial`, `excel_serial_1904`,
`unix_epoch`, `ymdhms`, `ymd`, `dmy`, `mdy`, `dmyhms`, `mdyhms`,
`dmyhm`, `mdyhm`, `ymdhm`, `ydm`, `myd` and `dym`. Prefer naming the
format explicitly over `auto` when your data mixes conventions:
`03/04/2024` is a different date under `dmy` than under `mdy`, and
nothing in the value itself says which was intended. `timezone` defaults
to the system zone. The analysis states which zone it used, so check
that line if your times matter to the hour.

When daylight saving time ends, a local clock time can occur twice. For
example, `2024-11-03 01:30:00` in New York can describe two instants an
hour apart. DateTime Converter and Time Interval Calculator may both
accept the ambiguous time. When elapsed hours matter, use timestamps
exported in UTC or retain each timestamp’s original offset, such as
`-04:00` or `-05:00`. Review ambiguous source records when the offset is
unavailable. [Repeated local
times](https://lubridate.tidyverse.org/reference/force_tz.html)

A numeric column is not automatically a date. `auto` reads numbers as
Excel serials or Unix epoch values and warns when the result is
implausible, so a column of clock times such as `930` is read as a date
in 1902 with a warning: check the warning and the preview. The
Comprehensive Time Interval Calculator refuses numbers it cannot read
unambiguously, such as five-digit day counts whose date depends on the
program that exported them. Format such a column as a date in the source
file and re-import it.

#### Extracting Components

Each `extract_*` switch adds a calendar component: `extract_year`,
`extract_month`, `extract_monthname`, `extract_day`, `extract_hour`,
`extract_minute`, `extract_second`, `extract_dayname`,
`extract_weeknum`, `extract_quarter` and `extract_dayofyear`. These are
useful for checking accrual patterns and for spotting data-entry
artifacts, such as every visit falling on the first of the month.

#### Writing Results Back to the Spreadsheet

The thirteen `*_out` options (`corrected_datetime_char`,
`corrected_datetime_numeric`, `year_out`, `month_out`, `monthname_out`,
`day_out`, `hour_out`, `minute_out`, `second_out`, `dayname_out`,
`weeknum_out`, `quarter_out` and `dayofyear_out`) are `type: Output`
options. They add columns to the jamovi spreadsheet, and jamovi’s
compiler does not turn Output options into arguments of the generated R
function, so they are available **from the jamovi interface only**. From
R, read the values off the results object instead.

### Calculating Time from Dates

#### Using the Comprehensive Time Interval Calculator

The jSurvival module includes a time interval calculator that works
directly from jamovi or R:

\
`# In jamovi: Survival > Data Preparation > Comprehensive Time Interval Calculator`\
`# Assign:`\
`# - Start Date Variable: Study entry date (e.g., SurgeryDate)`\
`# - End Date Variable: Event/censoring date (e.g., LastFollowUpDate)`\
`# - Time unit for results: months or years`\
\
[`library`](https://rdrr.io/r/base/library.html)`(`[`jsurvival`](https://github.com/sbalci/ClinicoPathJamoviModule/)`)`\
[`data`](https://rdrr.io/r/utils/data.html)`(``"histopathology"``, package ``=`` ``"jsurvival"``)`\
\
`ti_res`` ``<-`` `[`timeinterval`](https://www.serdarbalci.com/jsurvival/reference/timeinterval.md)`(`\
`  data ``=`` ``histopathology``,`\
`  dx_date ``=`` ``"SurgeryDate"``,`\
`  fu_date ``=`` ``"LastFollowUpDate"``,`\
`  time_format ``=`` ``"auto"``,`\
`  output_unit ``=`` ``"months"``,`\
`  time_basis ``=`` ``"calendar"`\
`)`\
`ti_res``$``summary`

#### Manual Calculation in R

\
`# Simulated example data with dates`\
[`set.seed`](https://rdrr.io/r/base/Random.html)`(``1``)`\
`clinical_data`` ``<-`` `[`data.frame`](https://rdrr.io/r/base/data.frame.html)`(`\
`  patient_id ``=`` ``1``:``100``,`\
`  diagnosis_date ``=`` `[`as.Date`](https://rdrr.io/r/base/as.Date.html)`(``"2020-01-01"``)`` ``+`` `[`sample`](https://rdrr.io/r/base/sample.html)`(``0``:``365``, ``100``, replace ``=`` ``TRUE``)``,`\
`  death_date ``=`` `[`as.Date`](https://rdrr.io/r/base/as.Date.html)`(``"2020-01-01"``)`` ``+`` `[`sample`](https://rdrr.io/r/base/sample.html)`(``200``:``1000``, ``100``, replace ``=`` ``TRUE``)``,`\
`  last_followup_date ``=`` `[`as.Date`](https://rdrr.io/r/base/as.Date.html)`(``"2023-12-31"``)`\
`)`\
`clinical_data``$``death_date``[`[`sample`](https://rdrr.io/r/base/sample.html)`(``100``, ``35``)``]`` ``<-`` ``NA`` ``# these patients are alive at last follow-up`\
\
`# In this simulation only, a missing death date means verified alive at last follow-up.`\
`# In a clinical export, a missing death date alone does not establish vital status.`\
`# Calculate time to death or verified censoring`\
`clinical_data``$``death_occurred`` ``<-`` ``!`[`is.na`](https://rdrr.io/r/base/NA.html)`(``clinical_data``$``death_date``)`\
`clinical_data``$``event_date`` ``<-`` `[`ifelse`](https://rdrr.io/r/base/ifelse.html)`(``clinical_data``$``death_occurred``,`\
`  ``clinical_data``$``death_date``,`\
`  ``clinical_data``$``last_followup_date`\
`)`\
`clinical_data``$``event_date`` ``<-`` `[`as.Date`](https://rdrr.io/r/base/as.Date.html)`(``clinical_data``$``event_date``, origin ``=`` ``"1970-01-01"``)`\
\
`# Time in months`\
`clinical_data``$``time_months`` ``<-`` `[`as.numeric`](https://rdrr.io/r/base/numeric.html)`(`\
`  `[`difftime`](https://rdrr.io/r/base/difftime.html)`(``clinical_data``$``event_date``, ``clinical_data``$``diagnosis_date``, units ``=`` ``"days"``)`\
`)`` ``/`` ``(``365.25`` ``/`` ``12``)`` ``# Fixed-duration months, not calendar months`\
\
`# Time in years`\
`clinical_data``$``time_years`` ``<-`` `[`as.numeric`](https://rdrr.io/r/base/numeric.html)`(`\
`  `[`difftime`](https://rdrr.io/r/base/difftime.html)`(``clinical_data``$``event_date``, ``clinical_data``$``diagnosis_date``, units ``=`` ``"days"``)`\
`)`` ``/`` ``365.25`` ``# Accounting for leap years`

These divisions use fixed-duration units. The Time Interval Calculator
defaults to calendar intervals for months and years and also offers a
standardized-duration basis; dates around month ends or leap days can
therefore give different fractional values. Choose and report one
convention. In the **Time Intervals: standardized and calendar-aware
months** workbook, compare the two exports row by row. In the **DateTime
Converter** workbook, compare the saved analyses for ISO year-month-day
text and Excel 1900-system serial dates. Check the matching dates and
the missing row before calculating an interval. Switch to the mixed-date
column on a copy to see a parse failure. [Saved jamovi
examples](https://www.serdarbalci.com/jsurvival/GUI_EXAMPLES.html)
Precalculated times in the survival analyses are used as supplied:
selecting an output unit does not convert them.

### Handling Time Zero Issues

#### Landmark Analysis

Use **Landmark time** in the analysis instead of shifting by hand; do
not do both, or time is shifted twice. All analyses (including Time
Interval Calculator) keep patients whose time is strictly greater than
the landmark (`T > L`), so a patient whose time equals the landmark
exactly is excluded, and a negative landmark is refused. General left
truncation, or delayed entry using `(start, stop, event)` columns, is a
different problem and is not supported here (only Survival Analysis
offers a specialized **Age as time scale** option on chronological age).

If you do need a landmark dataset outside jamovi:

\
`# Example: analyzing from a landmark 3 months after diagnosis`\
`landmark_time`` ``<-`` ``3`` ``# months`\
\
`# Include only patients still under observation after the landmark`\
`eligible_data`` ``<-`` `[`subset`](https://rdrr.io/r/base/subset.html)`(``clinical_data``, ``time_months`` ``>`` ``landmark_time``)`\
\
`# Adjust time origin to landmark`\
`eligible_data``$``time_from_landmark`` ``<-`` ``eligible_data``$``time_months`` ``-`` ``landmark_time`

#### Negative Time Values

\
`# Check for and handle negative times`\
`negative_times`` ``<-`` ``clinical_data``$``time_months`` ``<`` ``0`\
`if`` ``(`[`any`](https://rdrr.io/r/base/any.html)`(``negative_times``, na.rm ``=`` ``TRUE``)``)`` ``{`\
`  `[`print`](https://rdrr.io/r/base/print.html)`(`[`paste`](https://rdrr.io/r/base/paste.html)`(``"Found"``, `[`sum`](https://rdrr.io/r/base/sum.html)`(``negative_times``, na.rm ``=`` ``TRUE``)``, ``"negative time values"``)``)`\
\
`  ``# Review source records before correcting or excluding any observation.`\
`  ``records_to_review`` ``<-`` ``clinical_data``[`[`which`](https://rdrr.io/r/base/which.html)`(``negative_times``)``, ``]`\
`}`

## Event Indicator Preparation

The chunks from here on assume a fuller dataset than the dates above.
This code adds the columns they use:

\
[`library`](https://rdrr.io/r/base/library.html)`(`[`dplyr`](https://dplyr.tidyverse.org)`)`\
\
`n`` ``<-`` `[`nrow`](https://rdrr.io/r/base/nrow.html)`(``clinical_data``)`\
`alive`` ``<-`` `[`is.na`](https://rdrr.io/r/base/NA.html)`(``clinical_data``$``death_date``)`\
`clinical_data``$``vital_status`` ``<-`` `[`ifelse`](https://rdrr.io/r/base/ifelse.html)`(``alive``, ``"Alive"``, ``"Dead"``)`\
`clinical_data``$``death_cause`` ``<-`` `[`ifelse`](https://rdrr.io/r/base/ifelse.html)`(``alive``, ``NA``,`\
`  `[`sample`](https://rdrr.io/r/base/sample.html)`(`[`c`](https://rdrr.io/r/base/c.html)`(``"Cancer"``, ``"Cardiovascular"``, ``"Other"``)``, ``n``, replace ``=`` ``TRUE``)``)`\
`clinical_data``$``progression_status`` ``<-`` `[`sample`](https://rdrr.io/r/base/sample.html)`(`[`c`](https://rdrr.io/r/base/c.html)`(``"Stable Disease"``, ``"Progressive Disease"``)``,`\
`  ``n``, replace ``=`` ``TRUE``)`\
`clinical_data``$``recurrence_date`` ``<-`` ``clinical_data``$``diagnosis_date`` ``+`` ``180`\
`clinical_data``$``recurrence_date``[`[`sample`](https://rdrr.io/r/base/sample.html)`(``n``, ``60``)``]`` ``<-`` ``NA`\
`clinical_data``$``age_at_diagnosis`` ``<-`` `[`round`](https://rdrr.io/r/base/Round.html)`(`[`rnorm`](https://rdrr.io/r/stats/Normal.html)`(``n``, ``62``, ``10``)``)`\
`clinical_data``$``sex`` ``<-`` `[`sample`](https://rdrr.io/r/base/sample.html)`(`[`c`](https://rdrr.io/r/base/c.html)`(``"Female"``, ``"Male"``)``, ``n``, replace ``=`` ``TRUE``)`\
`clinical_data``$``tumor_grade`` ``<-`` `[`sample`](https://rdrr.io/r/base/sample.html)`(`[`paste`](https://rdrr.io/r/base/paste.html)`(``"Grade"``, ``1``:``4``)``, ``n``, replace ``=`` ``TRUE``)`\
`clinical_data``$``stage`` ``<-`` `[`sample`](https://rdrr.io/r/base/sample.html)`(`[`paste`](https://rdrr.io/r/base/paste.html)`(``"Stage"``, `[`c`](https://rdrr.io/r/base/c.html)`(``"I"``, ``"II"``, ``"III"``, ``"IV"``)``)``, ``n``, replace ``=`` ``TRUE``)`\
`clinical_data``$``treatment`` ``<-`` `[`sample`](https://rdrr.io/r/base/sample.html)`(`[`c`](https://rdrr.io/r/base/c.html)`(``"Standard"``, ``"Experimental"``)``, ``n``, replace ``=`` ``TRUE``)`\
`clinical_data``$``histology`` ``<-`` `[`sample`](https://rdrr.io/r/base/sample.html)`(`[`c`](https://rdrr.io/r/base/c.html)`(``"Adenocarcinoma"``, ``"Squamous"``, ``"Small cell"``)``, ``n``,`\
`  replace ``=`` ``TRUE``, prob ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``0.55``, ``0.40``, ``0.05``)``)`\
`clinical_data``$``biomarker_value`` ``<-`` `[`rlnorm`](https://rdrr.io/r/stats/Lognormal.html)`(``n``, meanlog ``=`` ``2``, sdlog ``=`` ``0.6``)`

### Creating Binary Event Variables

#### Death as Event

\
`# From death status variable`\
`clinical_data``$``death_binary`` ``<-`` `[`ifelse`](https://rdrr.io/r/base/ifelse.html)`(``clinical_data``$``vital_status`` ``==`` ``"Dead"``, ``1``, ``0``)`\
\
`# A death date can corroborate the indicator. Do not overwrite unknown status`\
`# with 0 simply because its death date is missing.`\
\
`# Verify coding`\
[`table`](https://rdrr.io/r/base/table.html)`(``clinical_data``$``death_binary``, ``clinical_data``$``vital_status``, useNA ``=`` ``"always"``)`

#### Other Events

\
`# Disease progression`\
`clinical_data``$``progression`` ``<-`` `[`ifelse`](https://rdrr.io/r/base/ifelse.html)`(``clinical_data``$``progression_status`` ``==`` ``"Progressive Disease"``, ``1``, ``0``)`\
\
`# Recurrence`\
`clinical_data``$``recurrence`` ``<-`` `[`ifelse`](https://rdrr.io/r/base/ifelse.html)`(``!`[`is.na`](https://rdrr.io/r/base/NA.html)`(``clinical_data``$``recurrence_date``)``, ``1``, ``0``)`

A composite needs the time of the FIRST event as well as the indicator.
**Outcome Organizer** (Survival \> Data Preparation) recodes the status
for OS, CSS, Competing Risks, RFS, PFS, DFS, TTP, and multi-state
outcomes. Composite endpoints need a **Recurrence/Progression
Variable**; DFS from vital status alone is available only under
**Multiple event levels**, with a warning. Outcome Organizer does not
compute the time, so derive that from the earliest of the event dates
with the Comprehensive Time Interval Calculator.

\
[`data`](https://rdrr.io/r/utils/data.html)`(``"histopathology"``, package ``=`` ``"jsurvival"``)`\
\
`oo_res`` ``<-`` `[`outcomeorganizer`](https://www.serdarbalci.com/jsurvival/reference/outcomeorganizer.md)`(`\
`  data ``=`` ``histopathology``,`\
`  outcome ``=`` ``"Outcome2"``,`\
`  outcomeLevel ``=`` ``NULL``,`\
`  recurrenceLevel ``=`` ``NULL``,`\
`  multievent ``=`` ``TRUE``,`\
`  dod ``=`` ``"DOD"``,`\
`  dooc ``=`` ``"DOOC"``,`\
`  awd ``=`` ``"AWD"``,`\
`  awod ``=`` ``"AWOD"``,`\
`  analysistype ``=`` ``"compete"``,`\
`  outputTable ``=`` ``TRUE`\
`)`\
`oo_res``$``outputTable``$``asDF`

### Multiple Event Types

#### Competing Risks Setup

\
`# Create separate indicators for different event types`\
`clinical_data``$``death_cancer`` ``<-`` `[`ifelse`](https://rdrr.io/r/base/ifelse.html)`(``clinical_data``$``death_cause`` ``==`` ``"Cancer"``, ``1``, ``0``)`\
`clinical_data``$``death_other`` ``<-`` `[`ifelse`](https://rdrr.io/r/base/ifelse.html)`(``clinical_data``$``death_cause`` ``==`` ``"Other"`` ``|`\
`  ``clinical_data``$``death_cause`` ``==`` ``"Cardiovascular"``, ``1``, ``0``)`\
\
`# For patients still alive, both should be 0`\
`alive_patients`` ``<-`` ``clinical_data``$``vital_status`` ``==`` ``"Alive"`\
`clinical_data``$``death_cancer``[``alive_patients``]`` ``<-`` ``0`\
`clinical_data``$``death_other``[``alive_patients``]`` ``<-`` ``0`\
\
`# Verify: sum should equal total deaths`\
[`table`](https://rdrr.io/r/base/table.html)`(`\
`  ``clinical_data``$``death_cancer`` ``+`` ``clinical_data``$``death_other``,`\
`  ``clinical_data``$``vital_status`\
`)`

## Data Quality Checks

### Consistency Checks

\
`# Function to perform data quality checks`\
`check_survival_data`` ``<-`` ``function``(``data``, ``time_var``, ``event_var``)`` ``{`\
`  ``checks`` ``<-`` `[`list`](https://rdrr.io/r/base/list.html)`(``)`\
\
`  ``# 1. Missing values`\
`  ``checks``$``missing_time`` ``<-`` `[`sum`](https://rdrr.io/r/base/sum.html)`(`[`is.na`](https://rdrr.io/r/base/NA.html)`(``data``[[``time_var``]``]``)``)`\
`  ``checks``$``missing_event`` ``<-`` `[`sum`](https://rdrr.io/r/base/sum.html)`(`[`is.na`](https://rdrr.io/r/base/NA.html)`(``data``[[``event_var``]``]``)``)`\
\
`  ``# 2. Negative or zero times`\
`  ``checks``$``negative_times`` ``<-`` `[`sum`](https://rdrr.io/r/base/sum.html)`(``data``[[``time_var``]``]`` ``<=`` ``0``, na.rm ``=`` ``TRUE``)`\
\
`  ``# 3. Event indicator values`\
`  ``event_values`` ``<-`` `[`unique`](https://rdrr.io/r/base/unique.html)`(``data``[[``event_var``]``]``)`\
`  ``checks``$``valid_events`` ``<-`` `[`all`](https://rdrr.io/r/base/all.html)`(``event_values`` `[`%in%`](https://rdrr.io/r/base/match.html)` `[`c`](https://rdrr.io/r/base/c.html)`(``0``, ``1``, ``NA``)``)`\
`  ``checks``$``event_table`` ``<-`` `[`table`](https://rdrr.io/r/base/table.html)`(``data``[[``event_var``]``]``, useNA ``=`` ``"always"``)`\
\
`  ``# 4. Extreme values`\
`  ``checks``$``extreme_times`` ``<-`` `[`list`](https://rdrr.io/r/base/list.html)`(`\
`    max_time ``=`` `[`max`](https://rdrr.io/r/base/Extremes.html)`(``data``[[``time_var``]``]``, na.rm ``=`` ``TRUE``)``,`\
`    min_time ``=`` `[`min`](https://rdrr.io/r/base/Extremes.html)`(``data``[[``time_var``]``]``, na.rm ``=`` ``TRUE``)``,`\
`    outliers ``=`` `[`sum`](https://rdrr.io/r/base/sum.html)`(``data``[[``time_var``]``]`` ``>`` `[`quantile`](https://rdrr.io/r/stats/quantile.html)`(``data``[[``time_var``]``]``, ``0.99``, na.rm ``=`` ``TRUE``)``, na.rm ``=`` ``TRUE``)`\
`  ``)`\
\
`  ``# 5. Event rate`\
`  ``checks``$``event_rate`` ``<-`` `[`mean`](https://rdrr.io/r/base/mean.html)`(``data``[[``event_var``]``]``, na.rm ``=`` ``TRUE``)`\
\
`  `[`return`](https://rdrr.io/r/base/function.html)`(``checks``)`\
`}`\
\
`# Run checks`\
`data_quality`` ``<-`` ``check_survival_data``(``clinical_data``, ``"time_months"``, ``"death_binary"``)`\
[`print`](https://rdrr.io/r/base/print.html)`(``data_quality``)`

### Outlier Detection

\
`# Identify potential outliers in survival times`\
`Q1`` ``<-`` `[`quantile`](https://rdrr.io/r/stats/quantile.html)`(``clinical_data``$``time_months``, ``0.25``, na.rm ``=`` ``TRUE``)`\
`Q3`` ``<-`` `[`quantile`](https://rdrr.io/r/stats/quantile.html)`(``clinical_data``$``time_months``, ``0.75``, na.rm ``=`` ``TRUE``)`\
`IQR`` ``<-`` ``Q3`` ``-`` ``Q1`\
\
`# Define outliers using 1.5 * IQR rule`\
`lower_bound`` ``<-`` ``Q1`` ``-`` ``1.5`` ``*`` ``IQR`\
`upper_bound`` ``<-`` ``Q3`` ``+`` ``1.5`` ``*`` ``IQR`\
\
`outliers`` ``<-`` ``clinical_data``$``time_months`` ``<`` ``lower_bound`` ``|`` ``clinical_data``$``time_months`` ``>`` ``upper_bound`\
[`print`](https://rdrr.io/r/base/print.html)`(`[`paste`](https://rdrr.io/r/base/paste.html)`(``"Found"``, `[`sum`](https://rdrr.io/r/base/sum.html)`(``outliers``, na.rm ``=`` ``TRUE``)``, ``"potential outliers"``)``)`\
\
`# Review outliers`\
`if`` ``(`[`sum`](https://rdrr.io/r/base/sum.html)`(``outliers``, na.rm ``=`` ``TRUE``)`` ``>`` ``0``)`` ``{`\
`  ``outlier_data`` ``<-`` ``clinical_data``[`\
`    ``outliers`` ``&`` ``!`[`is.na`](https://rdrr.io/r/base/NA.html)`(``outliers``)``,`\
`    `[`c`](https://rdrr.io/r/base/c.html)`(``"patient_id"``, ``"time_months"``, ``"death_binary"``)`\
`  ``]`\
`  `[`print`](https://rdrr.io/r/base/print.html)`(``outlier_data``)`\
`}`

## Handling Missing Data

### Missing Data Patterns

\
`# Assess missing data patterns`\
`# Create missingness indicator`\
`clinical_data``$``time_missing`` ``<-`` `[`is.na`](https://rdrr.io/r/base/NA.html)`(``clinical_data``$``time_months``)`\
`clinical_data``$``event_missing`` ``<-`` `[`is.na`](https://rdrr.io/r/base/NA.html)`(``clinical_data``$``death_binary``)`\
\
`# Missing data summary (avoid shadowing column names inside summarize())`\
`missing_summary`` ``<-`` ``clinical_data`` `[`%>%`](https://www.serdarbalci.com/jsurvival/reference/pipe.md)\
`  `[`summarize`](https://dplyr.tidyverse.org/reference/summarise.html)`(`\
`    n_total ``=`` `[`n`](https://dplyr.tidyverse.org/reference/context.html)`(``)``,`\
`    n_time_missing ``=`` `[`sum`](https://rdrr.io/r/base/sum.html)`(``time_missing``)``,`\
`    n_event_missing ``=`` `[`sum`](https://rdrr.io/r/base/sum.html)`(``event_missing``)``,`\
`    n_both_missing ``=`` `[`sum`](https://rdrr.io/r/base/sum.html)`(``time_missing`` ``&`` ``event_missing``)``,`\
`    complete_cases ``=`` `[`sum`](https://rdrr.io/r/base/sum.html)`(``!``time_missing`` ``&`` ``!``event_missing``)`\
`  ``)`\
\
[`print`](https://rdrr.io/r/base/print.html)`(``missing_summary``)`

### Strategies for Missing Data

#### Complete Case Analysis

\
`# Use only patients with complete survival data`\
`complete_data`` ``<-`` ``clinical_data``[``!`[`is.na`](https://rdrr.io/r/base/NA.html)`(``clinical_data``$``time_months``)`` ``&`\
`  ``!`[`is.na`](https://rdrr.io/r/base/NA.html)`(``clinical_data``$``death_binary``)``, ``]`\
\
[`print`](https://rdrr.io/r/base/print.html)`(`[`paste`](https://rdrr.io/r/base/paste.html)`(``"Complete cases:"``, `[`nrow`](https://rdrr.io/r/base/nrow.html)`(``complete_data``)``, ``"of"``, `[`nrow`](https://rdrr.io/r/base/nrow.html)`(``clinical_data``)``)``)`

#### Missing Vital Status

Keep unknown vital status missing until source review establishes event
status or a date at which the patient was verified event-free. A
last-contact date alone does not establish that status. Censoring at the
last verified event-free date assumes that the subsequent censoring is
non-informative for the estimand, conditional on modeled covariates
where applicable. Review loss to follow-up and perform appropriate
sensitivity analyses. Administrative censoring applies a fixed study-end
date and retains earlier observed events; it does not mean that everyone
is assigned a censored outcome.

\
`# Flag unknown status for review; do not impute an event-free outcome.`\
`unknown_status`` ``<-`` `[`is.na`](https://rdrr.io/r/base/NA.html)`(``clinical_data``$``death_binary``)`\
`records_needing_status_review`` ``<-`` ``clinical_data``[``unknown_status``, ``]`\
[`sum`](https://rdrr.io/r/base/sum.html)`(``unknown_status``)`

## Explanatory Variable Preparation

### Categorical Variables

#### Factor Ordering

\
`# Ensure proper ordering for categorical variables`\
`clinical_data``$``tumor_grade`` ``<-`` `[`factor`](https://rdrr.io/r/base/factor.html)`(``clinical_data``$``tumor_grade``,`\
`  levels ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``"Grade 1"``, ``"Grade 2"``, ``"Grade 3"``, ``"Grade 4"``)``,`\
`  ordered ``=`` ``TRUE`\
`)`\
\
`clinical_data``$``stage`` ``<-`` `[`factor`](https://rdrr.io/r/base/factor.html)`(``clinical_data``$``stage``,`\
`  levels ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``"Stage I"``, ``"Stage II"``, ``"Stage III"``, ``"Stage IV"``)``,`\
`  ordered ``=`` ``TRUE`\
`)`\
\
`# For unordered factors, set reference level`\
`clinical_data``$``treatment`` ``<-`` `[`factor`](https://rdrr.io/r/base/factor.html)`(``clinical_data``$``treatment``)`\
`clinical_data``$``treatment`` ``<-`` `[`relevel`](https://rdrr.io/r/stats/relevel.html)`(``clinical_data``$``treatment``, ref ``=`` ``"Standard"``)`

#### Handling Rare Categories

\
`# Inspect sparse categories before specifying a clinically justified grouping.`\
[`table`](https://rdrr.io/r/base/table.html)`(``clinical_data``$``histology``)`\
\
`# Illustration only: a count threshold cannot justify combining different diseases.`\
`rare_histologies`` ``<-`` `[`names`](https://rdrr.io/r/base/names.html)`(`[`table`](https://rdrr.io/r/base/table.html)`(``clinical_data``$``histology``)``)``[`[`table`](https://rdrr.io/r/base/table.html)`(``clinical_data``$``histology``)`` ``<`` ``10``]`\
`clinical_data``$``histology_grouped`` ``<-`` `[`as.character`](https://rdrr.io/r/base/character.html)`(``clinical_data``$``histology``)`\
`clinical_data``$``histology_grouped``[``clinical_data``$``histology_grouped`` `[`%in%`](https://rdrr.io/r/base/match.html)` ``rare_histologies``]`` ``<-`` ``"Other"`\
`clinical_data``$``histology_grouped`` ``<-`` `[`factor`](https://rdrr.io/r/base/factor.html)`(``clinical_data``$``histology_grouped``)`\
\
[`table`](https://rdrr.io/r/base/table.html)`(``clinical_data``$``histology_grouped``)`

### Continuous Variables

#### Age Preparation

\
`# Check age distribution`\
[`summary`](https://rdrr.io/r/base/summary.html)`(``clinical_data``$``age_at_diagnosis``)`\
\
`# Create age groups if needed`\
`clinical_data``$``age_group`` ``<-`` `[`cut`](https://rdrr.io/r/base/cut.html)`(``clinical_data``$``age_at_diagnosis``,`\
`  breaks ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``0``, ``50``, ``65``, ``80``, ``Inf``)``,`\
`  labels ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``"<=50"``, ``"51-65"``, ``"66-80"``, ``">80"``)``,`\
`  include.lowest ``=`` ``TRUE`\
`)`\
\
`# Continuous age per ten-year increase; preserves all age information.`\
`clinical_data``$``age_decades`` ``<-`` ``clinical_data``$``age_at_diagnosis`` ``/`` ``10`

#### Biomarker Preparation

\
`# Log transformation for skewed biomarkers`\
`clinical_data``$``log_biomarker`` ``<-`` `[`log10`](https://rdrr.io/r/base/Log.html)`(``clinical_data``$``biomarker_value`` ``+`` ``1``)`\
\
`# Standardization (z-score)`\
`clinical_data``$``biomarker_zscore`` ``<-`` `[`scale`](https://rdrr.io/r/base/scale.html)`(``clinical_data``$``biomarker_value``)``[``, ``1``]`\
\
`# Handle extreme values`\
`biomarker_99th`` ``<-`` `[`quantile`](https://rdrr.io/r/stats/quantile.html)`(``clinical_data``$``biomarker_value``, ``0.99``, na.rm ``=`` ``TRUE``)`\
`clinical_data``$``biomarker_winsorized`` ``<-`` `[`pmin`](https://rdrr.io/r/base/Extremes.html)`(``clinical_data``$``biomarker_value``, ``biomarker_99th``)`

## Data Validation

### Cross-Validation with Source Data

\
`# Compare calculated times with expected ranges`\
`validation_checks`` ``<-`` ``function``(``data``)`` ``{`\
`  ``issues`` ``<-`` `[`list`](https://rdrr.io/r/base/list.html)`(``)`\
\
`  ``# Check if all events occurred before end of study`\
`  ``study_end`` ``<-`` `[`as.Date`](https://rdrr.io/r/base/as.Date.html)`(``"2023-12-31"``)`\
`  ``late_events`` ``<-`` ``data``$``event_date`` ``>`` ``study_end`` ``&`` ``data``$``death_binary`` ``==`` ``1`\
`  ``issues``$``late_events`` ``<-`` `[`sum`](https://rdrr.io/r/base/sum.html)`(``late_events``, na.rm ``=`` ``TRUE``)`\
\
`  ``# Check if follow-up times are reasonable`\
`  ``unreasonable_followup`` ``<-`` ``data``$``time_months`` ``>`` ``240`` ``# > 20 years`\
`  ``issues``$``long_followup`` ``<-`` `[`sum`](https://rdrr.io/r/base/sum.html)`(``unreasonable_followup``, na.rm ``=`` ``TRUE``)`\
\
`  ``# Check for impossible age at events`\
`  ``impossible_age`` ``<-`` ``data``$``age_at_diagnosis`` ``<`` ``0`` ``|`` ``data``$``age_at_diagnosis`` ``>`` ``120`\
`  ``issues``$``impossible_age`` ``<-`` `[`sum`](https://rdrr.io/r/base/sum.html)`(``impossible_age``, na.rm ``=`` ``TRUE``)`\
\
`  `[`return`](https://rdrr.io/r/base/function.html)`(``issues``)`\
`}`\
\
`validation_results`` ``<-`` ``validation_checks``(``clinical_data``)`\
[`print`](https://rdrr.io/r/base/print.html)`(``validation_results``)`

### Final Dataset Preparation

\
`# Create final analysis dataset`\
`analysis_data`` ``<-`` ``clinical_data`` `[`%>%`](https://www.serdarbalci.com/jsurvival/reference/pipe.md)\
`  ``# Include only complete cases for primary analysis`\
`  `[`filter`](https://dplyr.tidyverse.org/reference/filter.html)`(``!`[`is.na`](https://rdrr.io/r/base/NA.html)`(``time_months``)``, ``!`[`is.na`](https://rdrr.io/r/base/NA.html)`(``death_binary``)``)`` `[`%>%`](https://www.serdarbalci.com/jsurvival/reference/pipe.md)\
`  ``# Remove patients with negative or zero follow-up time`\
`  `[`filter`](https://dplyr.tidyverse.org/reference/filter.html)`(``time_months`` ``>`` ``0``)`` `[`%>%`](https://www.serdarbalci.com/jsurvival/reference/pipe.md)\
`  ``# Remove patients with missing key covariates`\
`  `[`filter`](https://dplyr.tidyverse.org/reference/filter.html)`(``!`[`is.na`](https://rdrr.io/r/base/NA.html)`(``age_at_diagnosis``)``, ``!`[`is.na`](https://rdrr.io/r/base/NA.html)`(``stage``)``)`` `[`%>%`](https://www.serdarbalci.com/jsurvival/reference/pipe.md)\
`  ``# Select relevant variables`\
`  `[`select`](https://dplyr.tidyverse.org/reference/select.html)`(`\
`    ``patient_id``,`\
`    ``time_months``,`\
`    ``death_binary``,`\
`    ``age_at_diagnosis``,`\
`    ``age_group``,`\
`    ``sex``,`\
`    ``stage``,`\
`    ``tumor_grade``,`\
`    ``treatment``,`\
`    ``biomarker_value``,`\
`    ``histology_grouped`\
`  ``)`\
\
`# Final data summary`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"Final analysis dataset:\n"``)`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"N ="``, `[`nrow`](https://rdrr.io/r/base/nrow.html)`(``analysis_data``)``, ``"\n"``)`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"Events ="``, `[`sum`](https://rdrr.io/r/base/sum.html)`(``analysis_data``$``death_binary``)``, ``"\n"``)`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"Event rate ="``, `[`round`](https://rdrr.io/r/base/Round.html)`(`[`mean`](https://rdrr.io/r/base/mean.html)`(``analysis_data``$``death_binary``)`` ``*`` ``100``, ``1``)``, ``"%\n"``)`\
\
`# Median follow-up by reverse Kaplan-Meier: median(time) would be shortened by deaths`\
`followup_fit`` ``<-`` ``survival``::`[`survfit`](https://rdrr.io/pkg/survival/man/survfit.html)`(``survival``::`[`Surv`](https://rdrr.io/pkg/survival/man/Surv.html)`(``time_months``, ``1`` ``-`` ``death_binary``)`` ``~`` ``1``, data ``=`` ``analysis_data``)`\
`followup_fit`

## Export for jamovi

### CSV Export

\
`# Export cleaned data for use in jamovi`\
[`write.csv`](https://rdrr.io/r/utils/write.table.html)`(``analysis_data``, ``"survival_analysis_data.csv"``, row.names ``=`` ``FALSE``)`\
\
`# Include data dictionary`\
`data_dictionary`` ``<-`` `[`data.frame`](https://rdrr.io/r/base/data.frame.html)`(`\
`  variable ``=`` `[`names`](https://rdrr.io/r/base/names.html)`(``analysis_data``)``,`\
`  description ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(`\
`    ``"Patient identifier"``,`\
`    ``"Time from diagnosis to death or censoring (months)"``,`\
`    ``"Death indicator (1=death, 0=alive/censored)"``,`\
`    ``"Age at diagnosis (years)"``,`\
`    ``"Age group categories"``,`\
`    ``"Patient sex"``,`\
`    ``"Cancer stage"``,`\
`    ``"Tumor grade"``,`\
`    ``"Treatment received"``,`\
`    ``"Biomarker value"``,`\
`    ``"Histology type (grouped)"`\
`  ``)``,`\
`  type ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(`\
`    ``"Identifier"``,`\
`    ``"Continuous"``,`\
`    ``"Binary"``,`\
`    ``"Continuous"``,`\
`    ``"Categorical"``,`\
`    ``"Categorical"``,`\
`    ``"Ordinal"``,`\
`    ``"Ordinal"``,`\
`    ``"Categorical"``,`\
`    ``"Continuous"``,`\
`    ``"Categorical"`\
`  ``)`\
`)`\
\
[`write.csv`](https://rdrr.io/r/utils/write.table.html)`(``data_dictionary``, ``"data_dictionary.csv"``, row.names ``=`` ``FALSE``)`

## Quality Assurance Checklist

### Pre-Analysis Checklist

Before proceeding with survival analysis, verify:

- [ ] Time variable contains no negative values; review zero values
- [ ] Event indicator has a clear event value, which you select as the
  Event Level; any coding works
- [ ] Missing data patterns have been assessed and addressed
- [ ] Categorical variables have appropriate reference levels
- [ ] Continuous variables have been checked for outliers
- [ ] Data types are correct (numeric, factor, date)
- [ ] Sample size planning accounts for candidate parameters, event
  frequency and anticipated performance; a fixed events-per-variable
  rule does not establish adequacy ([Riley et al.,
  2020](https://www.bmj.com/content/368/bmj.m441.short))
- [ ] Follow-up time is sufficient for meaningful analysis

### Common Data Preparation Mistakes

1.  **Incorrect time calculation**: Using calendar time instead of time
    from study entry
2.  **Wrong event coding**: Selecting the censored value as the Event
    Level
3.  **Including impossible values**: Negative times, events after last
    follow-up
4.  **Wrong endpoint definition**: Overall survival counts all deaths;
    cause-specific cumulative incidence retains other causes as
    competing events
5.  **Improper handling of missing data**: Excluding too many patients
    without justification
6.  **Not checking assumptions**: Ignoring data distribution and
    outliers

## Conclusion

Proper data preparation is essential for reliable survival analysis
results. Key principles include:

1.  **Careful time calculation** with appropriate handling of dates and
    time zero
2.  **Consistent event coding** with validation against source data
3.  **Quality checks** to identify and resolve data issues
4.  **Appropriate handling of missing data** based on missingness
    patterns
5.  **Proper preparation of explanatory variables** with attention to
    clinical meaning

Taking time for thorough data preparation will ensure more reliable and
interpretable survival analysis results in jSurvival.
