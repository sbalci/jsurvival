# DateTime Converter

Convert datetime variables to standardized format and extract datetime
components (year, month, day, hour, minute, day name, week number,
quarter, etc.). Features automatic format detection, quality assessment,
and preview of converted data. Perfect for preparing datetime data for
analysis and creating time-based variables.

## Usage

``` r
datetimeconverter(
  data,
  datetime_var = NULL,
  datetime_format = "auto",
  two_digit_year = "standard",
  timezone = "system",
  preview_rows = 20,
  extract_year = FALSE,
  extract_month = FALSE,
  extract_monthname = FALSE,
  extract_day = FALSE,
  extract_hour = FALSE,
  extract_minute = FALSE,
  extract_second = FALSE,
  extract_dayname = FALSE,
  extract_weeknum = FALSE,
  extract_quarter = FALSE,
  extract_dayofyear = FALSE,
  show_quality_metrics = FALSE,
  show_summary = FALSE,
  show_explanations = FALSE,
  show_glossary = FALSE
)
```

## Arguments

- data:

  The data as a data frame containing datetime variable to convert.

- datetime_var:

  Variable containing datetime information in various formats. Can
  handle character strings, numeric values, or factors with datetime
  representations.

- datetime_format:

  DateTime format specification. 'Auto-detect' identifies the format
  from the shape of the text and warns when day-first and month-first
  parsing both succeed but disagree; year-month dates have no day, so
  they are set to the 1st of the month with a warning. Manual selection
  ensures accurate parsing for specific datetime formats; a text value
  that cannot have the selected format is left empty, and a numeric
  column that cannot be read in a text format is read as serial numbers,
  which the Format Detection panel then says. Excel serial numbers use
  the 1899-12-30 origin, which is exact for dates from 1900-03-01 onward
  (Excel's 1900 system wrongly counts a 29 February 1900). A serial
  number does not record which epoch produced it, so auto-detection
  assumes the 1900 system (the default in Windows Excel and in Mac Excel
  2011 and later) and discloses that assumption. Choose
  'excel_serial_1904' for files exported from Mac Excel 2008 or earlier;
  the same number is 1462 days later under that system.

- two_digit_year:

  How to read a two-digit year. The standard pivot maps 00-68 to
  2000-2068 and 69-99 to 1969-1999, so a date of birth written 14/04/75
  becomes 1975 whereas 14/04/55 becomes 2055 and 04/12/37 becomes 2037
  rather than 1955 or 1937. Choose 'Always in the past' for columns that
  cannot contain future dates - dates of birth, diagnosis dates,
  specimen dates - and any date that would land after today is moved
  back one century. Columns with four-digit years are unaffected by this
  setting.

- timezone:

  Timezone for datetime parsing. Provide an Olson identifier such as
  "Europe/Istanbul", "America/New_York", "UTC", or "system" to use the
  local machine timezone. Text dates and Excel serials (which carry no
  timezone) are read in this timezone; Unix epoch values are already
  instants and are not shifted.

- preview_rows:

  Number of rows to display in preview tables. Shows original values,
  corrected datetimes, and extracted components for quality checking.

- extract_year:

  Extract and display year component in preview table.

- extract_month:

  Extract and display month component in preview table.

- extract_monthname:

  Extract and display month name in preview table.

- extract_day:

  Extract and display day component in preview table.

- extract_hour:

  Extract and display hour component in preview table.

- extract_minute:

  Extract and display minute component in preview table.

- extract_second:

  Extract and display second component in preview table.

- extract_dayname:

  Extract and display day name in preview table.

- extract_weeknum:

  Extract and display week number in preview table. This is
  lubridate::week() (day-of-year divided into 7-day blocks starting 1
  January), NOT the ISO-8601 week. The two differ around the new year:
  2021-01-01 is week 1 here and ISO week 53 of 2020.

- extract_quarter:

  Extract and display quarter in preview table.

- extract_dayofyear:

  Extract and display day of year in preview table.

- show_quality_metrics:

  Display comprehensive quality metrics including parsing success rate,
  invalid dates, and data quality warnings.

- show_summary:

  Generate a plain-language summary suitable for copying into reports or
  clinical documentation.

- show_explanations:

  Display educational content explaining what this function does, when
  to use it, and how to interpret results.

- show_glossary:

  Display definitions of datetime-related terms (Excel serial dates,
  Unix epoch, timezones, etc.) to aid interpretation.

## Value

A results object containing:

|                                      |     |     |     |     |           |
|--------------------------------------|-----|-----|-----|-----|-----------|
| `results$notices`                    |     |     |     |     | a html    |
| `results$welcome`                    |     |     |     |     | a html    |
| `results$formatInfo`                 |     |     |     |     | a html    |
| `results$qualityCounts`              |     |     |     |     | a table   |
| `results$qualityMetrics`             |     |     |     |     | a html    |
| `results$conversionRows`             |     |     |     |     | a table   |
| `results$previewTable`               |     |     |     |     | a html    |
| `results$componentRows`              |     |     |     |     | a table   |
| `results$componentPreview`           |     |     |     |     | a html    |
| `results$qualityAssessment`          |     |     |     |     | a html    |
| `results$nlSummary`                  |     |     |     |     | a html    |
| `results$aboutPanel`                 |     |     |     |     | a html    |
| `results$caveatsPanel`               |     |     |     |     | a html    |
| `results$glossaryPanel`              |     |     |     |     | a html    |
| `results$corrected_datetime_char`    |     |     |     |     | an output |
| `results$corrected_datetime_numeric` |     |     |     |     | an output |
| `results$year_out`                   |     |     |     |     | an output |
| `results$month_out`                  |     |     |     |     | an output |
| `results$monthname_out`              |     |     |     |     | an output |
| `results$day_out`                    |     |     |     |     | an output |
| `results$hour_out`                   |     |     |     |     | an output |
| `results$minute_out`                 |     |     |     |     | an output |
| `results$second_out`                 |     |     |     |     | an output |
| `results$dayname_out`                |     |     |     |     | an output |
| `results$weeknum_out`                |     |     |     |     | an output |
| `results$quarter_out`                |     |     |     |     | an output |
| `results$dayofyear_out`              |     |     |     |     | an output |

Tables can be converted to data frames with `asDF` or
[`as.data.frame`](https://rdrr.io/r/base/as.data.frame.html). For
example:

`results$qualityCounts$asDF`

`as.data.frame(results$qualityCounts)`
