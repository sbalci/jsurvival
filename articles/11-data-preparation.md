# Data Preparation for Survival Analysis

## Begin with one patient

Start with the study question. Define when follow-up starts, what counts
as an event and when a participant was last known to be free of that
event. Keep time and status on the same patient record. For the standard
survival analyses, use one row per independent participant. Repeated
visits, recurrent events and delayed entry call for a design that
accounts for those observations.

In jamovi, open **Data Library → jsurvival** and use a copy of each
[synthetic
workbook](https://www.serdarbalci.com/jsurvival/GUI_EXAMPLES.html).
Select a result to inspect the saved settings.

| Workbook | What to verify |
|----|----|
| `datetimeconverter_example.omv` | Seven supplied dates parse. One row was empty at the start. |
| `timeinterval_example.omv` | The same 117 days yield two slightly different month values in row 1. |
| `outcomeorganizer_example.omv` | SIM001 died of another cause. Compare the two exported outcomes. |

Each survival model needs an elapsed time and an event indicator. For a
numeric 0/1 indicator, 1 denotes the event. For a binary factor,
explicitly select the event level. Keep separate event types for
cumulative incidence. Add grouping factors or predictors as required by
the model. Run the R examples below in order in a fresh session. They
are displayed without execution during the site build.

## Time Variable Preparation

### Check the date column

In **Survival → Data Preparation → DateTime Converter**, compare the two
saved analyses in `datetimeconverter_example.omv`. Both use UTC. The
first reads `iso_date` as year-month-day and adds a year column. Inspect
the leap day in the preview. In the second, Excel serial 43832 means 2
January 2020 under the 1900 system. Confirm the origin before selecting
the legacy 1904 system.

All seven supplied dates parsed, or 100% of nonmissing inputs. They
account for 7/8 rows (87.5%). Switch to `mixed_date` on a copy and
locate the malformed value. The row numbers in both previews identify
source rows even with a filter active. A failed conversion and a missing
source date require different checks.

``` r

library(jsurvival)

visits <- data.frame(
  id = 1:6,
  visit = c("2024-01-15 09:30:00", "2024-03-02 14:05:10", "2024-06-30 23:59:59",
            "2024-11-05 08:00:00", "2025-02-28 12:15:00", "not a date")
)

converted <- datetimeconverter(
  data            = visits,
  datetime_var    = "visit",
  datetime_format = "ymdhms",
  timezone        = "UTC",
  extract_year    = TRUE,
  extract_month   = TRUE,
  extract_quarter = TRUE,
  extract_dayname = TRUE,
  show_quality_metrics = TRUE
)
converted$conversionRows$asDF
```

In this R example all six rows contain text. Five parse (83.3%). The
preview identifies the sixth row, `not a date`, as a failed conversion.
Resolve failed values at source before calculating follow-up.

#### Formats

Use `ymd`, `dmy` or `mdy` to declare known date order. Append `hm` or
`hms` for a clock with minutes or seconds. Other options include `ydm`,
`myd`, `dym`, `excel_serial`, `excel_serial_1904`, `unix_epoch` and
`auto`. If a single column mixes conventions, standardize the source
first. The text `03/04/2024` alone cannot distinguish 3 April from 4
March.

Prefer four-digit years. Under the standard pivot `15-04-50` read as
`dmy` means 15 April 2050. **Always in the past** can move a future
two-digit year back a century when appropriate for the whole column. A
four-digit year such as `15 04 2050` must remain 2050. The comparison
uses today’s date in the selected timezone. A clock time later today
stays in the same year. Check planned visits separately.

The timezone defaults to the system setting. Use the actual recording
zone for local times. For native R date-times (`POSIXct`), the displayed
date and hour reflect the chosen zone, which can change the day without
changing the instant. Numeric Unix epochs are displayed in UTC. Excel
serials have no timezone. Elapsed time between two local midnights can
differ from 24 hours across a daylight-saving change. Where clocks skip
midnight, a whole-day Excel serial follows the date-only convention and
moves to the first valid time on that same date. Explicit clock times
inside a gap and dates skipped entirely remain empty. For example, in
`Pacific/Apia`, the date `2011-12-30` never occurred. Verify the
original entry and recording zone before using the record to calculate
follow-up.

In R, pairing a [native
timestamp](https://stat.ethz.ch/R-manual/R-devel/library/base/html/DateTimeClasses.html)
with a text timestamp in Time Interval Calculator preserves the native
instant. With `timezone = "utc"`, a New York start at 23:00 on 1 January
2020 is 04:00 UTC on 2 January. The interval to a text end time of
`2020-01-03 04:00:00` is one day.

Use clock hours 00 through 23. Exact `24:00` represents midnight at the
start of the next day. Values such as `24:30` or `12:13:61` are invalid.
Record seconds below 60. Never replace an invalid date with a zero
interval. When one endpoint is a native date and the other a timestamp,
the date uses the first valid local time on that day. In São Paulo, 4
November 2018 started at 01:00, so elapsed time to noon was 11 hours. If
the entire date was skipped, check the source before using that row.

When daylight saving time ends, a local clock time can occur twice. For
example, `2024-11-03 01:30:00` in New York can describe two instants an
hour apart. DateTime Converter and Time Interval Calculator may both
accept the ambiguous time. When elapsed hours matter, use timestamps
exported in UTC or retain each timestamp’s original offset, such as
`-04:00` or `-05:00`. Review ambiguous source records when the offset is
unavailable. See the [lubridate notes on repeated local
times](https://lubridate.tidyverse.org/reference/force_tz.html).

A numeric column is not automatically a date. `auto` reads numbers as
Excel serials or Unix epoch values and warns when the result is
implausible, so a column of clock times such as `930` is read as a date
in 1902. Review warnings and the preview. The Comprehensive Time
Interval Calculator refuses numbers it cannot read unambiguously, such
as five-digit day counts whose date depends on the program that exported
them. Format such a column as a date in the source file and re-import
it.

#### Extracting Components

Select the calendar components you need with `extract_year`,
`extract_month`, `extract_monthname`, `extract_day`, `extract_hour`,
`extract_minute`, `extract_second`, `extract_dayname`,
`extract_weeknum`, `extract_quarter` and `extract_dayofyear`. These are
useful for checking accrual patterns and for spotting data-entry
artifacts, such as every visit falling on the first of the month.

#### Writing Results Back to the Spreadsheet

In jamovi, save a corrected date as text or a number, or save any of the
eleven extracted components as spreadsheet columns. Verify the saved
year in the first workbook against the original text. These spreadsheet
output options are available **from the jamovi interface only**. In R,
`converted$conversionRows$asDF` returns the preview, limited to the
selected number of rows.

### Calculating Time from Dates

#### Using the Comprehensive Time Interval Calculator

In `timeinterval_example.omv`, select each saved **Comprehensive Time
Interval Calculator** result. Both use `start_date` and `end_date` as
year-month-day text. The first analysis exports standardized months to
**Calculated Time (months)**. The second exports calendar months to
**Calculated Time (months) (2)**. On a copy, select days and check that
the first row spans 117 days.

``` r

library(jsurvival)
dates <- data.frame(
  start_date = c("2017-04-16", "2020-01-31", "2019-01-31"),
  end_date = c("2017-08-11", "2020-02-29", "2019-02-28")
)
for (basis in c("standardized", "calendar")) {
  intervals <- timeinterval(
    data = dates, dx_date = "start_date", fu_date = "end_date",
    time_format = "ymd", output_unit = "months", time_basis = basis
  )
  print(intervals$summary)
}

# Check row 1 separately because both summaries round the maximum to 3.84.
c(standardized = 117 / 30.4375, calendar = 3 + 26 / 31)
```

The first pair reproduces the workbook’s first row. Standardized months
divide 117 by 30.4375, giving **3.844 months**. Calendar months count
three monthly anniversaries to 16 July and 26 of the next 31 days,
giving **3.839 months**. The other two pairs end on the final day of
February. Both span one calendar month, with 29 and 28 elapsed days
respectively. Calendar months are the default. Choose the basis
explicitly and report it. A precomputed elapsed time already has a unit.
The survival analysis unit selector declares that unit and leaves the
numeric values unchanged.

#### Manual Calculation in R

``` r

# Simulated example data with dates
set.seed(1)
clinical_data <- data.frame(
  patient_id = 1:100,
  diagnosis_date = as.Date("2020-01-01") + sample(0:365, 100, replace = TRUE),
  study_end = as.Date("2023-12-31")
)
clinical_data$death_date <- clinical_data$diagnosis_date + sample(1:1000, 100, replace = TRUE)
clinical_data$death_date[sample(100, 35)] <- NA

# In this simulation only, a missing death date means verified alive at last follow-up.
# In a clinical export, a missing death date alone does not establish vital status.
# Calculate time to death or verified censoring
clinical_data$death_occurred <- !is.na(clinical_data$death_date)
clinical_data$event_date <- clinical_data$study_end
died <- clinical_data$death_occurred
clinical_data$event_date[died] <- clinical_data$death_date[died]
days <- as.numeric(clinical_data$event_date - clinical_data$diagnosis_date)
stopifnot(all(days >= 0), all(clinical_data$event_date <= clinical_data$study_end))
clinical_data$time_months <- days / 30.4375
clinical_data$time_years <- days / 365.25
```

### Landmark analysis and time zero

Apply a landmark just once. The calculator retains known durations
**strictly greater** than the landmark and subtracts the landmark from
each retained value. For observed days `0, 1, 2, 3, 4, NA`, a one-day
landmark leaves three records with adjusted times `1, 2, 3` days. A
zero-day landmark leaves four positive durations. Switching the landmark
off also retains the zero-day observation. Track missing follow-up
separately from observations ending at or before the threshold.

For survival analysis, supply the original times when enabling the
landmark inside the model. If preparing a separate dataset in R,
restrict the same patients in the time, status and predictor columns,
then leave the model’s landmark switch off. A calculator with no event
information can check length of observation only. General delayed entry
requires a model with entry times.

``` r

# Example: analyzing from a landmark 3 months after diagnosis
landmark_time <- 3 # months

# Include only patients still under observation after the landmark
eligible_data <- subset(clinical_data, time_months > landmark_time)

# Adjust time origin to landmark
eligible_data$time_from_landmark <- eligible_data$time_months - landmark_time
```

#### Negative Time Values

``` r

# Check for and handle negative times
negative_times <- clinical_data$time_months < 0
if (any(negative_times, na.rm = TRUE)) {
  print(paste("Found", sum(negative_times, na.rm = TRUE), "negative time values"))

  # Review source records before correcting or excluding any observation.
  records_to_review <- clinical_data[which(negative_times), ]
}
```

## Event Indicator Preparation

Add simulated status, recurrence and predictor columns for the examples
that follow.

``` r

library(dplyr)

n <- nrow(clinical_data)
alive <- is.na(clinical_data$death_date)
clinical_data$vital_status <- ifelse(alive, "Alive", "Dead")
clinical_data$death_cause <- ifelse(alive, NA,
  sample(c("Cancer", "Cardiovascular", "Other"), n, replace = TRUE))
# The simulation assumes complete recurrence assessment through event_date.
clinical_data$recurrence <- as.integer(seq_len(n) %% 3 == 0 & days > 1)
clinical_data$recurrence_date <- as.Date(rep(NA_character_, n))
relapsed <- clinical_data$recurrence == 1
clinical_data$recurrence_date[relapsed] <- clinical_data$diagnosis_date[relapsed] +
  floor(days[relapsed] / 2)
clinical_data$age_at_diagnosis <- round(rnorm(n, 62, 10))
clinical_data$sex <- sample(c("Female", "Male"), n, replace = TRUE)
clinical_data$tumor_grade <- sample(paste("Grade", 1:4), n, replace = TRUE)
clinical_data$stage <- sample(paste("Stage", c("I", "II", "III", "IV")), n, replace = TRUE)
clinical_data$treatment <- sample(c("Standard", "Experimental"), n, replace = TRUE)
clinical_data$histology <- sample(c("Adenocarcinoma", "Squamous", "Small cell"), n,
  replace = TRUE, prob = c(0.55, 0.40, 0.05))
clinical_data$biomarker_value <- rlnorm(n, meanlog = 2, sdlog = 0.6)
```

### Creating Binary Event Variables

#### Death as Event

``` r

# From death status variable
clinical_data$death_binary <- match(clinical_data$vital_status, c("Alive", "Dead")) - 1L

# A death date can corroborate the indicator. Do not overwrite unknown status
# with 0 simply because its death date is missing.

# Verify coding
table(clinical_data$death_binary, clinical_data$vital_status, useNA = "always")
```

#### Recurrence or death

For this example, the first recorded recurrence or death defines the
event. A missing recurrence date alone cannot establish absence of
recurrence. Here the simulation supplies a separate recurrence indicator
and complete assessment to death or last follow-up.

``` r

clinical_data$first_event <- as.integer(
  clinical_data$recurrence == 1L | clinical_data$death_binary == 1L
)
clinical_data$first_date <- clinical_data$event_date
clinical_data$first_date[relapsed] <- clinical_data$recurrence_date[relapsed]
clinical_data$first_time <- as.numeric(
  clinical_data$first_date - clinical_data$diagnosis_date
) / 30.4375
stopifnot(all(clinical_data$first_time <= clinical_data$time_months))
```

Pair `first_event` with `first_time`. For a real composite endpoint,
verify the earliest qualifying date under the study definition and the
date through which each component was assessed. **Outcome Organizer**
recodes status but cannot infer an event date. A known qualifying event
establishes the composite indicator even if another component is
unknown. Its timing can still need review.

#### Compare two definitions of death

Open `outcomeorganizer_example.omv` and inspect both saved analyses.
SIM001 died of another cause at 3.844 months. Follow-up is identical
under both definitions. The overall-survival export counts this death as
an event. The competing-risk export assigns **Competing**. Reconcile 82
disease deaths plus 24 deaths from other causes with 106 overall deaths
and 44 censored records.

Use a verified patient identifier. With the event hierarchy enabled,
blank identifiers stay separate. An ID column called `myoutcome` must
identify the same patients as an identical column named `id`. The
hierarchy can retain multiple rows per patient. Resolve duplicates
before fitting an independent-patient model.

The separate R example below uses the 250-row `histopathology` dataset.
Its `Outcome2` column contains 65 deaths of each cause and 120 patients
alive.

``` r

data("histopathology", package = "jsurvival")

oo_res <- outcomeorganizer(
  data = histopathology,
  outcome = "Outcome2",
  outcomeLevel = NULL,
  recurrenceLevel = NULL,
  multievent = TRUE,
  dod = "DOD",
  dooc = "DOOC",
  awd = "AWD",
  awod = "AWOD",
  analysistype = "compete",
  outputTable = TRUE
)
oo_res$outputTable$asDF
```

### Multiple Event Types

#### Competing Risks Setup

``` r

# Create separate indicators for different event types
clinical_data$death_cancer <- ifelse(clinical_data$death_cause == "Cancer", 1, 0)
clinical_data$death_other <- ifelse(clinical_data$death_cause == "Other" |
  clinical_data$death_cause == "Cardiovascular", 1, 0)

# For patients still alive, both should be 0
alive_patients <- clinical_data$vital_status == "Alive"
clinical_data$death_cancer[alive_patients] <- 0
clinical_data$death_other[alive_patients] <- 0

# Verify: sum should equal total deaths
table(
  clinical_data$death_cancer + clinical_data$death_other,
  clinical_data$vital_status
)
```

## Data Quality Checks

### Consistency Checks

``` r

# Function to perform data quality checks
check_survival_data <- function(data, time_var, event_var) {
  checks <- list()

  # 1. Missing values
  checks$missing_time <- sum(is.na(data[[time_var]]))
  checks$missing_event <- sum(is.na(data[[event_var]]))

  # 2. Negative or zero times
  checks$negative_times <- sum(data[[time_var]] < 0, na.rm = TRUE)
  checks$zero_times <- sum(data[[time_var]] == 0, na.rm = TRUE)

  # 3. Event indicator values
  event_values <- unique(data[[event_var]])
  checks$valid_events <- all(event_values %in% c(0, 1, NA))
  checks$event_table <- table(data[[event_var]], useNA = "always")

  # 4. Extreme values
  checks$extreme_times <- list(
    max_time = max(data[[time_var]], na.rm = TRUE),
    min_time = min(data[[time_var]], na.rm = TRUE),
    outliers = sum(data[[time_var]] > quantile(data[[time_var]], 0.99, na.rm = TRUE), na.rm = TRUE)
  )

  # 5. Crude event proportion among verified observations
  if (checks$valid_events && any(!is.na(data[[event_var]]))) {
    checks$event_proportion <- mean(data[[event_var]], na.rm = TRUE)
  }

  return(checks)
}

# Run checks
data_quality <- check_survival_data(clinical_data, "time_months", "death_binary")
print(data_quality)
```

### Outlier Detection

Use these flags for source review. Long follow-up can be genuine, and
removing valid observations solely because of their duration changes the
risk sets.

``` r

# Identify potential outliers in survival times
Q1 <- quantile(clinical_data$time_months, 0.25, na.rm = TRUE)
Q3 <- quantile(clinical_data$time_months, 0.75, na.rm = TRUE)
IQR <- Q3 - Q1

# Define outliers using 1.5 * IQR rule
lower_bound <- Q1 - 1.5 * IQR
upper_bound <- Q3 + 1.5 * IQR

outliers <- clinical_data$time_months < lower_bound | clinical_data$time_months > upper_bound
print(paste("Found", sum(outliers, na.rm = TRUE), "potential outliers"))

# Review outliers
if (sum(outliers, na.rm = TRUE) > 0) {
  outlier_data <- clinical_data[
    outliers & !is.na(outliers),
    c("patient_id", "time_months", "death_binary")
  ]
  print(outlier_data)
}
```

## Handling Missing Data

### Missing Data Patterns

``` r

# Assess missing data patterns
# Create missingness indicator
clinical_data$time_missing <- is.na(clinical_data$time_months)
clinical_data$event_missing <- is.na(clinical_data$death_binary)

# Missing data summary (avoid shadowing column names inside summarize())
missing_summary <- clinical_data %>%
  summarize(
    n_total = n(),
    n_time_missing = sum(time_missing),
    n_event_missing = sum(event_missing),
    n_both_missing = sum(time_missing & event_missing),
    complete_cases = sum(!time_missing & !event_missing)
  )

print(missing_summary)
```

### Strategies for Missing Data

#### Complete Case Analysis

Count the records with both a time and a status. Review why data are
missing before deciding whether restricting the analysis to these
records is defensible.

``` r

# Use only patients with complete survival data
complete_data <- clinical_data[!is.na(clinical_data$time_months) &
  !is.na(clinical_data$death_binary), ]

print(paste("Complete cases:", nrow(complete_data), "of", nrow(clinical_data)))
```

#### Missing Vital Status

Keep unknown vital status missing until source review establishes event
status or a date at which the patient was verified event-free. A
last-contact date alone does not establish that status. Censoring at the
last verified event-free date assumes that the subsequent censoring is
non-informative for the estimand, conditional on modeled covariates
where applicable. Review loss to follow-up and perform appropriate
sensitivity analyses.

For administrative censoring, enter follow-up and the cutoff as
durations from the same origin in the same units. With a 12-month
cutoff, an event at month 12 remains an event. An event at month 13
becomes censored at 12. Use the exported truncated time alongside the
recoded status. Check diagnostics for missing cutoffs and unchanged rows
before fitting a model. All supplied durations and cutoffs must be
finite.

In competing-risk mode with event hierarchy, patient ID and follow-up
selected, check for contradictory death records. Suppose the same
patient has a death from another cause at month 2 and a disease death at
month 8. A cutoff at month 6 cannot resolve that conflict. Outcome
Organizer withholds the patient’s records and identifies affected rows
for source review. Reconcile the ID, cause and time of death before
running the analysis again. The same safeguard applies when either death
time is missing. The chosen priority applies to conflicting causes only
at a shared observed time. Without a follow-up variable the hierarchy
cannot verify chronology. Review all contradictory records against the
source.

For interval-censored data, keep times in both bounds when within-day
order matters. A lower bound of 13:00 and upper bound of 12:00 on the
same day are reversed. Leave only the open side missing for a one-sided
interval. Two missing bounds provide no observed endpoint. See the
[interval conventions for
Surv](https://stat.ethz.ch/R-manual/R-devel/library/survival/html/Surv.html).
This option checks the inputs for later analysis.

``` r

# Flag unknown status for review; do not impute an event-free outcome.
unknown_status <- is.na(clinical_data$death_binary)
records_needing_status_review <- clinical_data[unknown_status, ]
sum(unknown_status)
```

## Explanatory Variable Preparation

### Categorical Variables

#### Factor Ordering

``` r

# Ensure proper ordering for categorical variables
clinical_data$tumor_grade <- factor(clinical_data$tumor_grade,
  levels = c("Grade 1", "Grade 2", "Grade 3", "Grade 4"),
  ordered = TRUE
)

clinical_data$stage <- factor(clinical_data$stage,
  levels = c("Stage I", "Stage II", "Stage III", "Stage IV"),
  ordered = TRUE
)

# For unordered factors, set reference level
clinical_data$treatment <- factor(clinical_data$treatment)
clinical_data$treatment <- relevel(clinical_data$treatment, ref = "Standard")
```

#### Handling Rare Categories

``` r

# Inspect sparse categories before specifying a clinically justified grouping.
table(clinical_data$histology)

# Review event support before choosing a model.
with(clinical_data, table(histology, death_binary, useNA = "ifany"))
```

### Continuous Variables

#### Age Preparation

``` r

# Check age distribution
summary(clinical_data$age_at_diagnosis)

# Create age groups if needed
clinical_data$age_group <- cut(clinical_data$age_at_diagnosis,
  breaks = c(0, 50, 65, 80, Inf),
  labels = c("<=50", "51-65", "66-80", ">80"),
  include.lowest = TRUE
)

# Continuous age per ten-year increase; preserves all age information.
clinical_data$age_decades <- clinical_data$age_at_diagnosis / 10
```

#### Biomarker Preparation

``` r

# Log transformation for skewed biomarkers
clinical_data$log_biomarker <- log10(clinical_data$biomarker_value + 1)

# Standardization (z-score)
clinical_data$biomarker_zscore <- scale(clinical_data$biomarker_value)[, 1]

# Review extreme values in the source data before deciding whether to transform them.
summary(clinical_data$biomarker_value)
```

## Data Validation

### Compare with source records

``` r

# Compare calculated times with expected ranges
validation_checks <- function(data) {
  issues <- list()

  # Check if all events occurred before end of study
  study_end <- as.Date("2023-12-31")
  late_events <- data$event_date > study_end & data$death_binary == 1
  issues$late_events <- sum(late_events, na.rm = TRUE)

  # Check if follow-up times are reasonable
  unreasonable_followup <- data$time_months > 240 # > 20 years
  issues$long_followup <- sum(unreasonable_followup, na.rm = TRUE)

  # Check age at diagnosis
  impossible_age <- data$age_at_diagnosis < 0 | data$age_at_diagnosis > 120
  issues$impossible_age <- sum(impossible_age, na.rm = TRUE)

  return(issues)
}

validation_results <- validation_checks(clinical_data)
print(validation_results)
```

### Final Dataset Preparation

``` r

# Create final analysis dataset
analysis_data <- clinical_data %>%
  # Include only complete cases for primary analysis
  filter(!is.na(time_months), !is.na(death_binary)) %>%
  # Check same-day events separately. The illustrative data have no negative times.
  filter(time_months >= 0) %>%
  # Remove patients with missing key covariates
  filter(!is.na(age_at_diagnosis), !is.na(stage)) %>%
  # Select relevant variables
  select(
    patient_id,
    time_months,
    death_binary,
    age_at_diagnosis,
    age_group,
    sex,
    stage,
    tumor_grade,
    treatment,
    biomarker_value,
    histology
  )

# Final data summary
cat("Final analysis dataset:\n")
cat("N =", nrow(analysis_data), "\n")
cat("Events =", sum(analysis_data$death_binary), "\n")
cat("Observed event proportion =", round(mean(analysis_data$death_binary) * 100, 1), "%\n")

# Reverse Kaplan-Meier estimates potential follow-up with deaths treated as censored.
followup_fit <- survival::survfit(survival::Surv(time_months, 1 - death_binary) ~ 1, data = analysis_data)
followup_fit
```

## Export for jamovi

### CSV Export

Use a new working directory to avoid overwriting existing files. The
simulated data should produce 100 records, including 65 deaths. The
observed proportion of deaths across all follow-up is different from a
risk at a specified time.

``` r

# Export cleaned data for use in jamovi
write.csv(analysis_data, "survival_analysis_data.csv", row.names = FALSE)

# Include data dictionary
data_dictionary <- data.frame(
  variable = names(analysis_data),
  description = c(
    "Patient identifier",
    "Time from diagnosis to death or censoring (days divided by 30.4375)",
    "Death indicator (1=death, 0=right-censored)",
    "Age at diagnosis (years)",
    "Age group categories",
    "Patient sex",
    "Cancer stage",
    "Tumor grade",
    "Treatment received",
    "Biomarker value",
    "Histology type"
  ),
  type = c(
    "Identifier",
    "Continuous",
    "Binary",
    "Continuous",
    "Categorical",
    "Categorical",
    "Ordinal",
    "Ordinal",
    "Categorical",
    "Continuous",
    "Categorical"
  )
)

write.csv(data_dictionary, "data_dictionary.csv", row.names = FALSE)
```

## Quality Assurance Checklist

### Pre-Analysis Checklist

Check these items against the protocol and the original records.

Review negative and zero times against source records

Event and censor codes match the analysis, including any competing
events

Missing data patterns have been assessed and addressed

Categorical variables have appropriate reference levels

Continuous variables have been checked for outliers

Data types are correct (numeric, factor, date)

For prediction models, sample size planning accounts for candidate
parameters, event frequency and anticipated performance ([Riley et al.,
2020](https://pubmed.ncbi.nlm.nih.gov/32188600/))

Follow-up time is sufficient for meaningful analysis

Save the time origin, cutoff, endpoint definition, units, missing-data
decisions and exclusion counts alongside the analysis. A reader should
be able to reconstruct the time and status for an individual patient
from that record.
