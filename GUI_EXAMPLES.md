# Saved jamovi examples

Eleven simulated workbooks contain fifteen saved analyses covering all
nine jsurvival functions. Open a file below in jamovi, read its
introductory teaching note, then select an analysis in the results pane
to inspect its variables and settings. The native notes explain the
scenario, coding, saved setup, results and suggested next steps. Save
experiments under a new filename.

All eleven workbooks were checked and saved in jamovi 28.19 on macOS.
They can be opened directly. When jsurvival is installed in jamovi, they
are also available under Open → Data Library → jsurvival. The examples
are synthetic teaching material, not clinical evidence.

## Workbooks and saved features

The standard simulated survival cohort contains 150 independent
patients: 106 observed events and 44 right-censored observations. `time`
and `followup` are months; `event = 1` is the observed endpoint and
`event = 0` is censoring. `age` is in years and `marker` is a
standardized score in arbitrary units. Control and Treatment are
illustrative labels, not evidence of a treatment effect.

| Workbook in `data/` | Saved analysis and selected features |
|----|----|
| [`singlearm_example.omv`](https://github.com/sbalci/jsurvival/raw/master/data/singlearm_example.omv) | One whole-cohort Kaplan–Meier analysis with survival and cumulative event probability plots, confidence intervals, risk table, censor marks, diagnostics and natural-language summaries. The same 12-, 24- and 36-month boundaries illustrate survival estimates and rates per 100 person-months. |
| [`survival_example.omv`](https://github.com/sbalci/jsurvival/raw/master/data/survival_example.omv) | Pairwise log-rank comparison with Holm selected, bootstrap validation (200 resamples, seed 42), age adjustment, adjusted curves, a log-log plot, proportional-hazards diagnostics, Kaplan–Meier displays, summaries, explanations and REMARK guidance. RMST uses an explicit **24-month** horizon. |
| [`survivalcont_example.omv`](https://github.com/sbalci/jsurvival/raw/master/data/survivalcont_example.omv) | One continuous-marker Cox analysis with an exploratory optimal cut-off, grouped Kaplan–Meier curve, confidence intervals, risk table, exported cut-off group, grouped-model residual diagnostics, explanations and summaries. The selected cut-off requires independent validation. |
| [`multisurvival_example.omv`](https://github.com/sbalci/jsurvival/raw/master/data/multisurvival_example.omv) | One Cox model with categorical `group` and `stage`, continuous `age` and `marker`, Classic hazard ratio plot, proportional-hazards diagnostics and a summary. No interaction is fitted. |
| [`lassocox_example.omv`](https://github.com/sbalci/jsurvival/raw/master/data/lassocox_example.omv) | Two analyses compare `lambda.min` with `lambda.1se`, each using five CV folds, seed 123456 and standardization. Both contain CV, coefficient, coefficient-path and apparent risk-group plots, exported development risk scores, encoding/reproducibility details, reproducible R code and teaching explanations. |
| [`oddsratio_example.omv`](https://github.com/sbalci/jsurvival/raw/master/data/oddsratio_example.omv) | One Firth logistic model of `event` on `group`, `age` and `marker`, with explanations and the intentional nomogram safeguard described below. |
| [`oddsratio_binary_example.omv`](https://github.com/sbalci/jsurvival/raw/master/data/oddsratio_binary_example.omv) | One ordinary logistic model for 240 invented patients: nodal involvement at surgery is Positive versus Negative; regression predictors are `age`, `tumor_size` in millimetres and categorical `grade`. The separate `diagnostic_test` has explicit Positive/Negative coding for diagnostic metrics. Includes forest, prediction nomogram and explanations. |
| [`datetimeconverter_example.omv`](https://github.com/sbalci/jsurvival/raw/master/data/datetimeconverter_example.omv) | Two analyses of the same eight rows compare ISO text (YMD) and Excel serial dates (1900 system) in UTC. Both preview year, month and day. The ISO analysis exports year and the mixed text column lets you explore parsing failures. |
| [`outcomeorganizer_example.omv`](https://github.com/sbalci/jsurvival/raw/master/data/outcomeorganizer_example.omv) | Two analyses compare overall-survival and competing-risk recoding, each with an exported outcome, diagnostics, visualization, summary and glossary. AWOD/AWD are alive statuses; DOD/DOOC are disease/other-cause deaths. |
| [`histopathologySurvival.omv`](https://github.com/sbalci/jsurvival/raw/master/data/histopathologySurvival.omv) | Refreshed LVI comparison using `OverallTime` (months), `Outcome` (1 = death, 0 = right-censored) and `LVI` (Absent/Present) in a separate 250-record simulated cohort. Includes Kaplan–Meier curves and unadjusted Cox results. |
| [`timeinterval_example.omv`](https://github.com/sbalci/jsurvival/raw/master/data/timeinterval_example.omv) | Two analyses compare standardized with calendar-aware months, both with quality assessment, summary, glossary and exported calculated time. Standardized months are elapsed days / 30.4375; calendar months use whole monthly anniversaries plus the fraction of the actual span to the next anniversary. |

## Three checks you can repeat

1.  In Single Arm Survival, read the 12-month survival estimate of
    55.1%. Its complement is 44.9% in this one-event example. The rate
    in months 0–12 uses 66 events and 1,301.99 person-months, or 5.07
    events per 100 person-months. A rate and a probability have
    different denominators. A 12-month landmark leaves 73 people and 40
    subsequent events.
2.  In Survival Analysis, compare the areas under the two unadjusted
    curves through month 24. Control averages 16.08 months and Treatment
    11.47 months. The difference is 4.61 months. The age-adjusted Cox
    table answers a different question about relative hazards. With two
    groups the sole log-rank comparison gives p = 0.01894, unchanged by
    Holm adjustment. The group-only Cox model has an apparent C-index of
    0.571 and a bootstrap-corrected value of 0.568. Check the number of
    successful resamples on each row. It can differ across metrics even
    when 200 were requested.
3.  In Continuous Marker Survival, the continuous hazard ratio is 1.86
    per unit. The saved split assigns marker values at or below −0.93 to
    low. The residual tables show up to 100 cases and 100 event times
    from the grouped Cox fit. Turn off the cut-off on a copy to examine
    the continuous fit. The candidate cut-off histogram counts
    thresholds tested in this sample.

## Interpreting the other workbooks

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

To replay a LASSO analysis, keep the row order, event and censor labels,
factor levels and fold settings. Open **Output Options** and check
**Reproducibility details** for the R, glmnet and survival versions used
by that fit. Package versions in a bibliography can differ from the
runtime versions. In the saved examples, both rules use five folds and
seed 123456. The selected penalties are approximately 0.04445 and
0.26032.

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

The refreshed DateTime preview displays whole calendar components as
integers. For local timestamps in a repeated daylight-saving hour,
supply the actual UTC offset or convert to UTC before importing. Keep
the Excel workbook’s original 1900 or 1904 date system when converting
serials.

Interactions, alternate forest styles, other endpoint types, themes and
all export formats are not exhaustively demonstrated or validated by
this suite.

## Verification

The 1.2.0 workbook validation passed **355 checks** across eleven
archives, fifteen saved analyses and **25 cached figures**. Run
`Rscript --vanilla data-raw/validate-gui-examples.R` from the module
root to repeat the archive and numerical checks. The validator checks
analysis identities, result errors, workbook options, figure resources
and teaching notes. It also checks cohort counts, date conversion, both
month definitions, endpoint codes, the pairwise log-rank p-value, the
group model’s C-index, bootstrap optimism corrections, Cox hazard
ratios, logistic odds ratios and diagnostic counts, both LASSO syntax
blocks, both sets of 150 exported LASSO scores, Firth estimates and
profile intervals, and the Firth safeguard.

The validator reconstructs the person-time intervals from individual
records, integrates the group survival curves to 24 months and checks
the exported marker groups and residuals against their respective Cox
models. It also checks the saved PNG headers and the exercises in the
cached HTML.

## Local module bundle

Use the jamovi module compiler to build a candidate `.jmo` from the
release source. Install the candidate through **Sideload** for local
testing and record its platform, jamovi series and checksum in the
release qualification record. [Jamovi distribution
instructions](https://dev.jamovi.org/tutorial/tuts0111-distributing-modules/)
[Release
checklist](https://github.com/sbalci/jsurvival/blob/master/RELEASE_CHECKLIST.md)
[Historical bundle verification
log](https://github.com/sbalci/jsurvival/blob/master/data-raw/gui-examples-bundle-20261118.json)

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
- The validator reads nominal Integer/Output columns in the outcome and
  marker workbooks directly from the archive because
  `jmvReadWrite::read_omv()` currently rejects that combination. It
  verifies competing-risk labels separately from physical factor storage
  codes; validation does not modify the workbook.
- Refresh `data-raw/gui-examples-sha256.txt` after final saves, then
  rerun the validator and archive integrity checks against the final
  files.
