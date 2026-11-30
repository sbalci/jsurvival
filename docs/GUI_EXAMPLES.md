# Saved jamovi examples

Ten synthetic workbooks contain thirteen saved analyses covering all
nine jsurvival functions. Open a file below in jamovi, read its
introductory teaching note, then select an analysis in the results pane
to inspect its variables and settings. The native notes explain the
scenario, coding, saved setup, results and suggested next steps. Save
experiments under a new filename.

The analyses were configured and saved through the jamovi GUI on macOS
using jamovi 28.17.0.0. They can be opened directly. After rebuilding
and installing this source, they are also registered under Open → Data
Library → jsurvival. The examples are synthetic teaching material, not
clinical evidence.

## Workbooks and saved features

The survival cohorts contain 150 independent simulated patients: 106
observed events and 44 right-censored observations. `time` and
`followup` are months; `event = 1` is the observed endpoint and
`event = 0` is censoring. `age` is in years and `marker` is a
standardized score in arbitrary units. Control and Treatment are
illustrative labels, not evidence of a treatment effect.

| Workbook in `data/` | Saved analysis and selected features |
|----|----|
| [`singlearm_example.omv`](https://github.com/sbalci/jsurvival/raw/master/data/singlearm_example.omv) | One whole-cohort Kaplan–Meier analysis with confidence intervals, risk table, censor marks, person-time rates and natural-language summaries. |
| [`survival_example.omv`](https://github.com/sbalci/jsurvival/raw/master/data/survival_example.omv) | One group comparison with age adjustment, adjusted curves, proportional-hazards diagnostics, Kaplan–Meier displays, summaries, explanations and REMARK guidance. RMST uses an explicit **24-month** horizon. |
| [`survivalcont_example.omv`](https://github.com/sbalci/jsurvival/raw/master/data/survivalcont_example.omv) | One continuous-marker Cox analysis with an exploratory optimal cut-off, grouped Kaplan–Meier curve, confidence intervals, risk table, exported cut-off group, explanations and summaries. The selected cut-off requires independent validation. |
| [`multisurvival_example.omv`](https://github.com/sbalci/jsurvival/raw/master/data/multisurvival_example.omv) | One Cox model with categorical `group` and `stage`, continuous `age` and `marker`, finalfit forest, proportional-hazards diagnostics and a summary. No interaction is fitted. |
| [`lassocox_example.omv`](https://github.com/sbalci/jsurvival/raw/master/data/lassocox_example.omv) | Two analyses compare `lambda.min` with `lambda.1se`, each using five CV folds, seed 123456 and standardization. Both contain CV, coefficient, coefficient-path and apparent risk-group plots, exported development risk scores, encoding/reproducibility details, reproducible R code and teaching explanations. |
| [`oddsratio_example.omv`](https://github.com/sbalci/jsurvival/raw/master/data/oddsratio_example.omv) | One Firth logistic model of `event` on `group`, `age` and `marker`, with explanations and the intentional nomogram safeguard described below. |
| [`oddsratio_binary_example.omv`](https://github.com/sbalci/jsurvival/raw/master/data/oddsratio_binary_example.omv) | One ordinary logistic model for 240 invented patients: nodal involvement at surgery is Positive versus Negative; regression predictors are `age`, `tumor_size` in millimetres and categorical `grade`. The separate `diagnostic_test` has explicit Positive/Negative coding for diagnostic metrics. Includes forest, prediction nomogram and explanations. |
| [`datetimeconverter_example.omv`](https://github.com/sbalci/jsurvival/raw/master/data/datetimeconverter_example.omv) | One analysis of eight ISO-date rows using YMD and UTC, year/month/day extraction, an exported year, quality assessment, summary, explanatory notes and glossary. Alternative columns demonstrate malformed text and Excel serial dates when selected. |
| [`outcomeorganizer_example.omv`](https://github.com/sbalci/jsurvival/raw/master/data/outcomeorganizer_example.omv) | Two analyses compare overall-survival and competing-risk recoding, each with an exported outcome, diagnostics, visualization, summary and glossary. AWOD/AWD are alive statuses; DOD/DOOC are disease/other-cause deaths. |
| [`timeinterval_example.omv`](https://github.com/sbalci/jsurvival/raw/master/data/timeinterval_example.omv) | Two analyses compare standardized with calendar-aware months, both with quality assessment, summary, glossary and exported calculated time. Standardized months are elapsed days / 30.4375; calendar months use whole monthly anniversaries plus the fraction of the actual span to the next anniversary. |

The outcome workbook retains 82 disease deaths, 24 other-cause deaths
and 44 censored records. Its overall-survival export counts both death
categories as events. Its competing-risk export uses **Censored / Event
/ Competing** labels to preserve the distinction when passed to survival
analyses; the underlying endpoint coding is 0 / 1 / 2, respectively.
Recoding alone does not infer the time to a composite endpoint’s first
event or fit a multistate model.

In the binary pathology workbook, the diagnostic table contains TP = 79,
FP = 20, FN = 12 and TN = 129. These unadjusted test summaries are
separate from the logistic model of age, tumour size and grade. Its
prediction nomogram shows the fitted model; it does not establish
prediction accuracy in new data. Likewise, LASSO risk-group separation
and displayed development-sample performance are apparent results, not
external validation.

See
[`data-raw/gui-example-feature-map.md`](https://github.com/sbalci/jsurvival/blob/master/data-raw/gui-example-feature-map.md)
for additional settings to explore beyond the saved starting points.

## Expected safeguards and presentation notes

The original odds-ratio workbook deliberately retains the Firth nomogram
notice: this implementation does not produce a Firth nomogram.
Diagnostic metrics also wait for a selected diagnostic predictor and
explicit positive/negative levels. Its model and forest are complete.
Because its binary event outcome comes from records with differing
follow-up, these odds ratios are not fixed-horizon survival risks,
diagnostic accuracy estimates or risk ratios. Use the separate binary
pathology workbook for the completed diagnostic workflow.

In v1.1.6, DateTime Converter’s component preview table was repaired so
whole calendar components (`year`, `month`, `day`, etc.) render as
integers with clean blank cells on missing rows instead of `2024.000` or
`NaN`. Re-running `datetimeconverter_example.omv` in jamovi refreshes
the saved preview table.

Interactions, alternate forest styles, other endpoint types, themes and
all export formats are not exhaustively demonstrated or validated by
this suite.

## Verification

`Rscript --vanilla data-raw/validate-gui-examples.R` passes **252
checks** across ten workbooks and thirteen completed module analyses
(verified on 2026-11-29). It verifies identities, analysis/result
errors, requested cached figures and their resources, catalog metadata
and exact native teaching notes. Independent checks cover cohort counts,
date conversion, both month definitions, both outcome mappings,
multivariable Cox HRs, binary logistic ORs and diagnostic counts, LASSO
settings/coefficient arithmetic and the Firth safeguard. The archives
contain 21 requested cached figures in total.

All ten annotated workbooks were reopened and saved in jamovi 28.17.0.0.
Their native teaching introductions are preserved in the results pane
and cached HTML exports.

## Local module bundle

Release candidate `.jmo` bundles are built directly from the tagged
`jsurvival` repository with `jmvtools::build()` and verified before
jamovi library submission (see `RELEASE_CHECKLIST.md`). The historical
bundle verification log is archived in
[`data-raw/gui-examples-bundle-20261118.json`](https://github.com/sbalci/jsurvival/blob/master/data-raw/gui-examples-bundle-20261118.json).

## Maintaining the files

- `data-raw/gui-examples.R` reproduces the original data only and
  refuses to overwrite saved workbooks. Configure analyses through
  jamovi and save them before validating; a completed status alone does
  not prove that requested images were cached. Render figures and save
  again when necessary.
- `data-raw/oddsratio-binary-example.R` generates the separate synthetic
  binary pathology dataset. Its logistic and diagnostic settings are
  saved through jamovi.
- `data-raw/gui-examples.yaml` maintains Data Library metadata.
  `Rscript --vanilla data-raw/register-gui-examples.R` synchronizes the
  entries without hand-editing the generated analysis registry.
  `prepare()` preserves the dataset section.
- `data-raw/gui-example-tutorials.json` maintains teaching
  introductions. `python3 data-raw/annotate-gui-examples.py` updates
  native jamovi notes while preserving data, model results and figures;
  `--check` verifies them without writing. Open and save in jamovi to
  refresh the cached HTML export as well.
- The validator reads nominal Integer/Output columns in the outcome
  workbook directly from the archive because
  [`jmvReadWrite::read_omv()`](https://sjentsch.github.io/jmvReadWrite/reference/read_omv.html)
  currently rejects that combination. It verifies competing-risk labels
  separately from physical factor storage codes; validation does not
  modify the workbook.
- Refresh `data-raw/gui-examples-sha256.txt` after final saves, then
  rerun the validator and archive integrity checks against the final
  files.
