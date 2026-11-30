# Treatment Response Analysis in Oncology

> **Ships in a different module.** This article also uses `crosstable`
> (**ClinicoPathDescriptives**), `summarydata`
> (**ClinicoPathDescriptives**), `waterfall` (**OncoPath**), which
> jsurvival does not provide. Install the module named beside each
> analysis, or the umbrella ClinicoPath module, to follow those steps.

## Introduction

This vignette demonstrates treatment response analysis for oncology
studies using ClinicoPath functions. Treatment response evaluation is
crucial for assessing therapy effectiveness and making clinical
decisions.

## Setup

\
[`library`](https://rdrr.io/r/base/library.html)`(``ClinicoPath``)`\
[`library`](https://rdrr.io/r/base/library.html)`(`[`dplyr`](https://dplyr.tidyverse.org)`)`\
[`library`](https://rdrr.io/r/base/library.html)`(`[`ggplot2`](https://ggplot2.tidyverse.org)`)`\
\
`# Load treatment response data`\
[`data`](https://rdrr.io/r/utils/data.html)`(``treatmentResponse``)`\
\
`# Display data structure`\
[`head`](https://rdrr.io/r/utils/head.html)`(``treatmentResponse``)`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"Dataset dimensions:"``, `[`dim`](https://rdrr.io/r/base/dim.html)`(``treatmentResponse``)``, ``"\n"``)`

## Basic Response Analysis

### Response Distribution

\
`# Analyze response categories using basic R`\
`if``(``"Response"`` `[`%in%`](https://rdrr.io/r/base/match.html)` `[`names`](https://rdrr.io/r/base/names.html)`(``treatmentResponse``)``)`` ``{`\
`  `[`cat`](https://rdrr.io/r/base/cat.html)`(``"Response Categories:\n"``)`\
`  `[`print`](https://rdrr.io/r/base/print.html)`(`[`table`](https://rdrr.io/r/base/table.html)`(``treatmentResponse``$``Response``, useNA ``=`` ``"ifany"``)``)`\
`}`` ``else`` ``{`\
`  `[`cat`](https://rdrr.io/r/base/cat.html)`(``"Available variables in treatmentResponse:\n"``)`\
`  `[`print`](https://rdrr.io/r/base/print.html)`(`[`names`](https://rdrr.io/r/base/names.html)`(``treatmentResponse``)``)`\
`}`

### Summary Statistics by Response Category

\
`# Basic summary statistics`\
`continuous_vars`` ``<-`` `[`names`](https://rdrr.io/r/base/names.html)`(``treatmentResponse``)``[`[`sapply`](https://rdrr.io/r/base/lapply.html)`(``treatmentResponse``, ``is.numeric``)``]`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"Continuous variables available:\n"``)`\
[`print`](https://rdrr.io/r/base/print.html)`(``continuous_vars``)`\
\
`# Example summary`\
`if``(`[`length`](https://rdrr.io/r/base/length.html)`(``continuous_vars``)`` ``>`` ``0``)`` ``{`\
`  `[`summary`](https://rdrr.io/r/base/summary.html)`(``treatmentResponse``[``continuous_vars``]``)`\
`}`

## Advanced Analysis with ClinicoPath Functions

### Cross-tabulation Analysis

\
`# Example of proper crosstable usage for treatment response`\
`categorical_vars`` ``<-`` `[`names`](https://rdrr.io/r/base/names.html)`(``treatmentResponse``)``[`[`sapply`](https://rdrr.io/r/base/lapply.html)`(``treatmentResponse``, ``function``(``x``)`` `[`is.factor`](https://rdrr.io/r/base/factor.html)`(``x``)`` ``||`` `[`is.character`](https://rdrr.io/r/base/character.html)`(``x``)``)``]`\
\
`if``(`[`length`](https://rdrr.io/r/base/length.html)`(``categorical_vars``)`` ``>=`` ``2``)`` ``{`\
`  ``crosstable``(`\
`    data ``=`` ``treatmentResponse``,`\
`    vars ``=`` ``categorical_vars``[``1``:``2``]``,`\
`    group ``=`` ``categorical_vars``[``1``]`\
`  ``)`\
`}`` ``else`` ``{`\
`  `[`cat`](https://rdrr.io/r/base/cat.html)`(``"Cross-tabulation analysis available with appropriate categorical variables"``)`\
`}`

### Data Summary Analysis

\
`# Example of proper summarydata usage`\
`if``(`[`length`](https://rdrr.io/r/base/length.html)`(``continuous_vars``)`` ``>`` ``0`` ``&&`` `[`length`](https://rdrr.io/r/base/length.html)`(``categorical_vars``)`` ``>`` ``0``)`` ``{`\
`  ``summarydata``(`\
`    data ``=`` ``treatmentResponse``,`\
`    vars ``=`` ``continuous_vars``[``1``:`[`min`](https://rdrr.io/r/base/Extremes.html)`(``2``, `[`length`](https://rdrr.io/r/base/length.html)`(``continuous_vars``)``)``]``,`\
`    date_vars ``=`` `[`character`](https://rdrr.io/r/base/character.html)`(``0``)``,`\
`    grvar ``=`` ``categorical_vars``[``1``]`\
`  ``)`\
`}`` ``else`` ``{`\
`  `[`cat`](https://rdrr.io/r/base/cat.html)`(``"Summary data analysis available with appropriate variables"``)`\
`}`

## Visualization Examples

### Waterfall Plot Analysis

\
`# Waterfall plot example`\
`# Note: Requires specific data structure with PatientID, ResponseVar, TimeVar`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"Waterfall Plot Analysis:\n"``)`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"- Requires: PatientID, ResponseVar, TimeVar columns\n"``)`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"- Shows individual patient treatment responses\n"``)`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"- Gold standard for oncology response visualization\n\n"``)`\
\
`# Check if required columns exist`\
`required_cols`` ``<-`` `[`c`](https://rdrr.io/r/base/c.html)`(``"PatientID"``, ``"Response"``, ``"Month"``)`\
`available_cols`` ``<-`` `[`intersect`](https://generics.r-lib.org/reference/setops.html)`(``required_cols``, `[`names`](https://rdrr.io/r/base/names.html)`(``treatmentResponse``)``)`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"Available required columns:"``, `[`paste`](https://rdrr.io/r/base/paste.html)`(``available_cols``, collapse ``=`` ``", "``)``, ``"\n"``)`\
\
`# Example usage (commented out to avoid errors)`\
`# waterfall(`\
`#   data = treatmentResponse,`\
`#   patientID = "PatientID",`\
`#   responseVar = "Response", `\
`#   timeVar = "Month"`\
`# )`

### Swimmer Plot Analysis

\
`# Swimmer plot example`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"Swimmer Plot Analysis:\n"``)`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"- Shows individual patient timelines\n"``)`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"- Displays treatment duration and clinical events\n"``)`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"- Useful for tracking patient follow-up\n\n"``)`\
\
`# Check data structure for swimmer plots`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"For swimmer plots, data should include:\n"``)`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"- Patient identifiers\n"``)`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"- Treatment start/end times\n"``)`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"- Clinical events and timelines\n"``)`

## Response Evaluation Guidelines

### RECIST Criteria

\
`# RECIST response categories explanation`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"RECIST Response Categories:\n"``)`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"- Complete Response (CR): Disappearance of all target lesions\n"``)`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"- Partial Response (PR): >=30% decrease in sum of target lesions\n"``)`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"- Progressive Disease (PD): >=20% increase in sum of target lesions\n"``)`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"- Stable Disease (SD): Neither PR nor PD criteria met\n\n"``)`\
\
`# Check if RECIST categories are present in data`\
`recist_cols`` ``<-`` `[`grep`](https://rdrr.io/r/base/grep.html)`(``"RECIST|Response"``, `[`names`](https://rdrr.io/r/base/names.html)`(``treatmentResponse``)``, value ``=`` ``TRUE``, ignore.case ``=`` ``TRUE``)`\
`if``(`[`length`](https://rdrr.io/r/base/length.html)`(``recist_cols``)`` ``>`` ``0``)`` ``{`\
`  `[`cat`](https://rdrr.io/r/base/cat.html)`(``"RECIST-related columns found:"``, `[`paste`](https://rdrr.io/r/base/paste.html)`(``recist_cols``, collapse ``=`` ``", "``)``, ``"\n"``)`\
`}`

### Statistical Considerations

\
`# Response rate calculations`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"Statistical Considerations for Treatment Response:\n\n"``)`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"1. Overall Response Rate (ORR) = (CR + PR) / Total patients\n"``)`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"2. Disease Control Rate (DCR) = (CR + PR + SD) / Total patients\n"``)`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"3. Confidence intervals should be calculated for response rates\n"``)`\
[`cat`](https://rdrr.io/r/base/cat.html)`(``"4. Consider stratification by patient characteristics\n\n"``)`\
\
`# Example calculation if response data is available`\
`if``(``"Response"`` `[`%in%`](https://rdrr.io/r/base/match.html)` `[`names`](https://rdrr.io/r/base/names.html)`(``treatmentResponse``)`` ``||`` `[`length`](https://rdrr.io/r/base/length.html)`(``recist_cols``)`` ``>`` ``0``)`` ``{`\
`  `[`cat`](https://rdrr.io/r/base/cat.html)`(``"Response rate analysis can be performed with available data\n"``)`\
`}`` ``else`` ``{`\
`  `[`cat`](https://rdrr.io/r/base/cat.html)`(``"Load appropriate response data for rate calculations\n"``)`\
`}`

## Integration with jamovi

All functions demonstrated in this vignette are available through
jamovi’s graphical interface:

1.  **Data Summary**:
    `Exploration > ClinicoPath Descriptives > Summary Data`
2.  **Cross-tabulations**:
    `Exploration > ClinicoPath Comparisons > Cross Tables`
3.  **Visualization**: Specialized plots available through ClinicoPath
    menu

The jamovi interface provides point-and-click access to these
specialized oncology analysis tools, making them accessible to clinical
researchers without programming experience.

## Further Resources

- **Clinical Workflow Vignette**: For integrating response analysis into
  complete study workflows
- **Visualization Gallery**: For advanced customization of oncology
  plots\
- **Getting Started Guide**: For basic ClinicoPathDescriptives
  functionality
- **Individual Function Vignettes**: For detailed parameter usage and
  examples

## Best Practices

1.  **Data Preparation**: Ensure consistent response coding across all
    patients
2.  **Missing Data**: Handle missing responses appropriately in analysis
3.  **Time Points**: Use consistent assessment time points for
    comparability
4.  **Quality Control**: Validate response assessments and resolve
    discrepancies
5.  **Statistical Power**: Consider sample size requirements for
    detecting response differences
