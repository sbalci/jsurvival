# jsurvival release qualification

Record evidence for the exact candidate identified by source commit, module
version, artifact SHA-256, build platform and jamovi series. The historical
records below describe earlier source and artifacts. The teaching workbooks,
download links and saved options are indexed in `GUI_EXAMPLES.md`.

Keep the numerical and native checks alongside the candidate. Prior audit
records, including the adjusted-curve and interaction-forest repairs, are in
the maintainer's `docs/audit/` review directory.

## Before submission

1. Verify the Survival Analysis adjusted curves on the final candidate.
   The curves and table share one fitted model, retaining baseline strata, age strata
   or both. Keep the independent baseline-hazard probability regressions and restored
   drawing-state checks green. Recalculate figures from earlier candidates.
2. Verify the repaired interaction forests on the final candidate. Both styles show
   every fitted coefficient, its conditioning values, confidence interval and caption.
   Restore the caption layout with drawing state. A conditional main-effect HR is not
   an overall effect; an interaction coefficient is a ratio of HRs, not a subgroup HR.
3. Make statistical repairs in the canonical ClinicoPath source and synchronize the
   sibling through the maintained distribution tooling. Verify parity after generation;
   do not hand-edit `.h.R`, `.Rd`, `NAMESPACE` or analysis registry entries in
   `0000.yaml`. Its module-owned datasets section is maintained with the dataset
   registration helper and preserved by `prepare()`.
4. Rerun the shipped suite, affected numerical tests and the independent oracle on the
   final source. Run `R CMD build` and `R CMD check --no-manual --no-vignettes` on its tarball.
   Vignettes are excluded from the R tarball by this repository's `.Rbuildignore`, so
   render the documentation separately. The 2026-11-08 online build could not resolve
   `cloud.r-project.org`; retain a successful online build as a submission check.
   Distinguish executed examples from deliberately
   disabled illustrative chunks.
5. Rebuild the candidate after any source repair. Record its SHA-256, platform and
   jamovi series; repeat archive/source and bundled-engine checks on that exact file.
   A matching version number alone does not identify an artifact.
6. In the desktop app, test empty, valid and invalid analyses. Change options
   and data, save and reopen `.omv` files, resize plots, and inspect light and
   dark themes, copied tables and PNG/PDF exports. Open the bundled workbooks
   through the Data Library and compare saved assignments, native notes and
   recalculated results. Record the app version and candidate digest with the
   results for each desktop workflow.
7. Recalculate older saved adjusted curves, interaction forests and DateTime parsing
   tables; cached output can still contain the former labels/percentages.
8. Check metadata, NEWS, citations, dataset descriptions and bundled licenses again.
   Update website sources and confirm a normal online site build on the release checkout.
   Do not describe numerical agreement as external clinical validation.

## Candidate 1.2.0 · 2026-12-26 · revision 7

Use **`jsurvival_1.2.0_20261226-r7.jmo`** for local macOS arm64 testing.
The same-version build from 25 December can misidentify a Cox coefficient
or fit the wrong interaction. Recalculate older analyses before interpreting
or exporting the results. Check competing causes of death, group and stratum
names, previously reported ratios near zero and any copied LASSO syntax.
Statistical defaults and the 1.2.0 release date remain unchanged.

| Local artifact | SHA-256 |
| --- | --- |
| JMO · 52,102,136 bytes | `d4bbbb9df4b4bef04fc03a8e56ccd42e0745c62a11f167321a8bb2d2149f011f` |
| R source tarball · 1,365,228 bytes | `a4342eb8bbaa3c34380b066c00c479e251530e42695b869ddffdf8ab1150ac7f` |

The local installation uses jamovi 28.19.0, R 4.6.0 and cached dependencies.
The working trees include uncommitted changes on top of jsurvival `fe509e6`
and ClinicoPathJamoviModule `375a738a3`. Retain the exact artifact hashes
and the local record in `docs/audit/REPAIR_JSURVIVAL_20261226-0949.md`.

- The installed analysis code passed 2,962 assertions with source fixtures.
  The source archive passed `R CMD check --no-manual --no-vignettes` with
  2,671 passes and 18 source-only skips. The separately rendered local site
  includes 14 articles. The release gate reported no blockers or advisories. The distribution
  planner reported 85 unchanged files. All eight analyses with output
  columns preserved row identity through protocol buffer serialization.
- The bundled engine passed the survival and preparation references,
  including 34 scalar comparisons and 17,062 preparation values. The
  collision example now reports HR 0.38 for the continuous predictor.
  The corrected interaction HR agrees with the reference at 1.00988.
- All 355 saved-example checks passed across 11 files, 15 analyses and
  25 cached figures. Both copies of each workbook match the sources and
  installation. The two LASSO examples reproduced all 300 saved scores.
- The Turkish catalog has 4,463 translated messages. The updated
  [workbook guide](GUI_EXAMPLES.md) explains the new pairwise and bootstrap
  options and the separate age-adjusted model.

Before distributing, record the release commit, rebuild with clean dependencies
and repeat the platform checks above, including the minimum supported version.
Confirm the versions in the reproducibility tables on the distribution build.
These are local tests on synthetic data and do not establish clinical validity.

## Superseded candidate 1.2.0 · 2026-12-25 · revision 5

Revision 5 was the local candidate on 25 December. The revision suffix
identifies the local artifact. The module version and statistical
defaults remain unchanged. This build includes uncommitted edits to jsurvival
`fe509e6` and ClinicoPathJamoviModule `375a738a3`. The build used cached
dependencies on macOS arm64 with jamovi 28.19.0 and R 4.6.0.

| Local artifact | SHA-256 |
| --- | --- |
| JMO · 52,086,257 bytes | `b7a28e9264a38fa9c526ed930c954612d3cab1bb6cd8aa0e23910d9ec4db2098` |
| R source tarball · 1,353,215 bytes | `155d8ee133f0f780aea6a7669e98c34322ffb7c46022057696e5fdb8e2bae580` |

### Evidence for revision 5

- All 2,754 assertions passed with source fixtures and the installed package
  from the checked tarball. Zero skips, failures, errors or warnings.
  `R CMD check --no-manual --no-vignettes` returned OK with 2,463 passes and
  18 source-dependent skips. These runs overlap.
- Release gate findings were zero blocking and zero advisory. The namespace
  check covered 56 test files and the installed smoke test scanned 1,317
  functions. All 30 output options were wired. Regeneration proposed no
  file changes and retained the release date.
- In the extracted JMO, 34 survival and rate comparisons agreed within
  8 × 10⁻¹⁵. Checks of Cox and penalized predictions, diagnostic counts,
  17,062 endpoint and time values, and 20 conflicting-event cases passed.
- All 3,076 archive entries passed CRC checks. Both copies of each of the 11
  teaching workbooks matched the source and installation. All 348 saved-file
  checks passed across 15 analyses and 25 figures. The separate validator
  reported that RProtoBuf was built with R 4.6.1.
- In jamovi, remove the grouped outcome, the categorical model variable for
  adjusted curves or the negative diagnostic level on **copies**. Save, close
  and reopen each file. All three cases showed guidance and cleared dependent
  estimates in the application and saved preview. The main Cox estimates
  remained available after removing only the curve grouping.
- The README example ran in jamovi's R. The site built with all 14 articles.
  Pandoc reported its deprecated math flag. Both catalogs passed format checks
  and the Turkish catalog has 4,455 translated entries.

Recalculate older analyses and recheck any text or counts copied from them.
The [change notes](NEWS.md) describe the affected results and the
[workbook guide](GUI_EXAMPLES.md) lists the saved arguments. The maintainer's
local evidence is in `docs/audit/REPAIR_JSURVIVAL_20261225-2112.md`.

**Before submission**, record the distribution commit, perform a clean
dependency build and repeat the desktop checks above on the supported platforms
and the declared minimum jamovi version (2.7.27). The three targeted reopen
tests cover specific repairs. Full theme, export and cross-platform checks
remain open. Synthetic checks do not establish external clinical validity.
No tag, publication or library submission was made.

## Superseded candidate 1.2.0 · 2026-12-25

The initial local macOS candidate was **`jsurvival_1.2.0_20261225.jmo`**.
The undated file with the same version belongs to an earlier build. The source
was the working tree based on jsurvival `fe509e6` and ClinicoPathJamoviModule
`375a738a3`. The version and statistical defaults were retained. The changes
are uncommitted. The local build used cached dependencies on Apple silicon,
jamovi 28.19.0 and R 4.6.0. No library submission has been made.

| Artifact | SHA-256 |
| --- | --- |
| Dated JMO, 52,063,999 bytes | `c899850c5babaec883c3638a9a3d92ed3af7449fcb0acad3f82a96366abbcdd7` |
| R source tarball, built without vignettes | `20081a13d8a0cca257bd2b1292b10750bdcf6987c97a64eca65a3696accf5f01` |

### Results on the revised source and local build

| Check | Result |
| --- | --- |
| Full suite with source fixtures | 2,267 assertions passed. Zero failures, errors, skips or warnings. |
| R package check | Status OK with `--no-manual --no-vignettes`. 1,976 assertions passed. The installed test context skipped 18 source-dependent tests, all exercised in the full suite. |
| Registration and installed package | Nine analyses, zero release gate findings, 1,297 functions scanned without smoke-test findings, no foreign namespace resolutions in 51 test files. |
| Shared sources | 48 comparisons passed across the two working trees. The umbrella and sibling maintain separate package namespaces. |
| Independent numerical checks | Repeated inside jamovi's R with the dated archive extracted. 34 survival and rate comparisons agreed within 8 × 10⁻¹⁵. Cox, penalized score, concordance, logistic and diagnostic checks passed. All 17,062 endpoint, duration and date values agreed. |
| Workbooks | 11 GUI saves, 15 completed analyses and 25 cached figures. 348 saved-example checks passed. Input values were preserved. The standalone validator emitted a build-version warning for RProtoBuf built with R 4.6.1. |
| Archive and installation | 3,076 unique members with valid CRCs. Both copies of each workbook matched the source and installation. The installed manifest, R code database and language catalogs matched the candidate. |
| Documentation | README example executed. Online pkgdown build succeeded and all 14 articles were present. The Turkish catalog compiled with 4,427 translated entries. |

Read [the change notes](NEWS.md) before reusing earlier results. The
[workbook guide](GUI_EXAMPLES.md) lists saved settings and exercises. All eleven
files were opened and saved in jamovi. The installed Data Library listed all
eleven. Single-arm, grouped and marker examples were reopened there before the
last marker explanation change. The revised marker file was saved again and
reopened from the final installation with all three figures. The other ten
archives were unchanged in that last rebuild.

### Repeating the checks

Run from the jsurvival root. For numerical checks, install the candidate into an
isolated library first or use jamovi's R with the extracted module and app
libraries. Confirm the path printed on the first line of the numerical run.
The workbook validator reads the files in `data/`.

```sh
python3 ../ClinicoPathJamoviModule/tools/release_gate.py --root .
Rscript --vanilla data-raw/validate-release-numerics.R
python3 data-raw/annotate-gui-examples.py --check
Rscript --vanilla data-raw/validate-gui-examples.R
shasum -a 256 -c data-raw/gui-examples-sha256.txt
shasum -a 256 jsurvival_1.2.0_20261225-r5.jmo
R CMD build --no-build-vignettes .
R CMD check --no-manual --no-vignettes jsurvival_1.2.0.tar.gz
Rscript --vanilla _build_site.R
```

### Remaining release checks

Record the committed source revision used for distribution and verify a clean
dependency build. Repeat installation and the desktop workflows above on the
declared minimum jamovi version (2.7.27) and other target platforms. On the final
artifact explicitly exercise adjusted curves and interaction forests, theme and
size changes, copy/export and invalid-to-valid transitions. Check the remaining
translated labels in context. Numerical agreement on simulated inputs does
not establish clinical performance. The local review is recorded in
`docs/audit/MODULE_AUDIT_REPORT_20261225-2012.md`.

## Candidate 1.2.0 · 2026-12-20

The pre-submission audit covered all nine analyses registered in `jamovi/0000.yaml`
on the working tree based on `a8aa0b9` (version `1.2.0`, released date updated to
`2026-12-20`). See [NEWS](NEWS.md) for the complete list of statistical, logical,
clinical, localization, and documentation updates.

| Analysis | Main 1.2.0 audit repairs & verification |
| --- | --- |
| Single Arm Survival | Discrete-visit competing-risk medians retained when multiple subjects remain at risk with multiple events at the final scheduled visit; explicit numeric `0`/`1` `outcomeLevel` accepted for zero-event 0/1 columns; reverse-KM fallback uses filtered usable times only. |
| Survival Analysis | Complete-separation / monotone-likelihood detection on unstratified, stratified, and age-adjusted Cox fits (blanking divergent HRs and withholding `cox.zph()` PH testing); bootstrap internal validation excludes dropped levels/divergent fits and unstable near-null slope ratios; age-stratified KM origin ordering and step-edged CI ribbons; stratified calibration per-stratum horizon check and age-band stratification matching; DFS `multievent` support without `dod`/`dooc`; role-distinctness validation (keeping `explanatory == strata_variable` graceful note); accurate KM median prose; competing-risk explanations; KMunicate and cumhaz median-line plot wiring; pairwise 0-vs-0 exclusion from `p.adjust`; zero-PT group retention; RMST exhausted-curve support; direct age-standardization scaling and endpoint-accurate column titles; age-as-time-scale stratification. |
| Continuous Survival | `calculatedcutoff` declared `measureType: nominal` with `factor` levels `c("low", "high")`; integer-rowname guard on exported `Output` columns; zero-time rows handled cleanly inside `rpart(method = "exp")` tree search; balanced quantile fallback `min_group_size` enforcement; zero-event and constant-marker guards before Cox fitting. |
| Multivariable Survival | `survival::strata` bound cleanly for both `finegray()` call sites (runs without `survival` attached); automatic marginality expansion for higher-order interactions; standardized g-computation withheld when aliased interaction cells occur; Fine-Gray `fittedTable` blanks aliased rows and shows conditioning suffixes; landmark exclusions added to `text2`; stratification variables excluded from opening predictor count; `.plotKM` display names, `varTitle` placeholders, `outcomeredefined` UI enablement, and unit-default notes fixed. |
| LASSO Cox | Non-integer rowname guard for `riskScore`; logical predictors encoded as two-level factors; `path_plot` keyed by unique internal column identifiers; `glmnet 5.0+` clipping guard checks training-fold-centered linear predictors, resets discarded-pass warnings, and flags unresolved clipping (`stop_at <= 2L`). |
| Odds Ratio | Firth forest plot fits on cleaned syntactic column names (preventing original-name collisions), preserves literal backticks inside factor level names, never falls back to unpenalized MLE plots, drops reference-only extreme blocks, checks univariable Firth convergence, and qualifies extreme-OR notices; character/logical predictors coerced to factors before validation/EPV/separation/colon checks; `NA`/`NaN` bounds matched in `.markNonEstimableOR()`; non-unit 2-value numeric conversion disclosed. |
| Outcome Organizer | Competing-risk hand-off summaries stay consistent when zero competing events remain after administrative censoring; competing-risk hierarchy retains at most one terminal death per patient; administrative censoring uses the `keep` denominator and permits plausible early cutoffs on indolent/mature cohorts; `rfs` + `multievent` emits disease-conflict warnings matching `dfs`. |
| DateTime Converter | Preserves year-boundary ISO-8601 `Z` and basic ISO `Z` timestamps; ignores military `HHMM` (`1800`–`2159`) tokens during year checks; preserves mixed pre-1970/post-1973 Unix epoch seconds under `auto`; honors manual text formats on 5–8 digit packed numbers; fixes `two_digit_year = "past"` with 4-digit clock/offset tokens; checks `ranking$tied` and packed `YYYYMMDD` in ambiguity detection. |
| Time Interval Calculator | Landmark boundary aligned strictly to `T > L` (including `L = 0`), matching all survival analyses; numeric Unix epoch seconds supported from `datetimeconverter`; timezone-matched day/month ambiguity check; fractional Excel serial detection; `.restoreLeadingZeros()` requires at least one full-width value. |

### Qualification evidence

- **Full shipped R source suite** (`Rscript --vanilla`, `ClinicoPath` refused):
  **1,880 passing assertions across 40 test files** (including 49+ new regression
  assertions in `tests/testthat/test-jsurvival-audit-fixes-20261220.R`), `0` failures,
  `0` errors, `0` skips (`ClinicoPath loaded at the end: FALSE`).
- **Installed-namespace smoke** (`tools/submodule_smoke.R`): **`RESULT jsurvival PASS (0 findings, 1284 functions scanned)`**.
- **Static release gate** (`tools/release_gate.py --root ../jsurvival`): **`0 blocking, 0 advisory`**,
  `4,389` i18n msgids (`0` unused, `0` missing, `0` `po`/`json` drift), `msgfmt -c` clean.
- **Additional guards:** `check_state_guards.py` `0` unguarded reads; `theme_safe_html.py` `0` hits;
  `check_uyaml_duplicate_names.py` `OK` across all 9 `.u.yaml` files; `check_test_namespaces.R`
  `40 R test files; 0 foreign umbrella resolutions`.
- **`R CMD build` + `R CMD check --no-manual --no-vignettes`:** **`Status: OK`**
  (`0` errors, `0` warnings, `0` notes; installed size `5.1 MB`; R `4.6.0`, macOS `27.3` arm64).
- **Candidate archive:** **`jsurvival_1.2.0.jmo`**, `51,618,088` bytes, macOS arm64,
  jamovi `28.19.0.0`, R `4.6.0`. SHA-256
  `bc26ca4c541687151d62021d8a26756f187edcb9f5c9b9fff74297612d1feadf`.
  Archive CRC passed (`No errors detected in compressed data`), installed into jamovi `28.19.0.0`
  (`Module installed successfully`). Extracted `.jmo` bundled engine passed all 4 targeted
  verification checks (complete-separation Cox + PH withheld, stratified Fine-Gray + nomogram
  without `survival` attached, Firth colliding names + literal backtick level, `timeinterval`
  strict `T > L` landmark; `ClinicoPath loaded: FALSE`).
- **Headless UI panel harness** (jamovi `28.19.0.0` `analysisui.html` client): **8 of 8**
  non-events panels rendered with `placeholder present = false; errors = undefined`
  (`datetimeconverter`, `lassocox`, `oddsratio`, `outcomeorganizer`, `singlearm`, `survival`,
  `survivalcont`, `timeinterval`). `multisurvival` carries `multisurvival.events.js` (CommonJS
  `require`), which cannot be executed by the CommonJS-less harness.
- **Saved GUI examples** (`data-raw/validate-gui-examples.R`): **`PASS: 287 saved-example checks`**
  across 11 workbooks, 15 analyses, and 22 cached figures.
- **Documentation & pkgdown site:** Fixed `R/jsurvival-package.R` scope/URL; updated `NEWS.md`,
  `README.Rmd` → `README.md`, `GUI_EXAMPLES.md`, and 7 vignettes; removed 12 stray local HTMLs
  and `.quarto/`; excluded `RELEASE_CHECKLIST.md` in `.github/workflows/pkgdown.yaml`.
  All **15** `README.Rmd` + vignette `.Rmd` files executed cleanly (`0` failures).
  Clean `docs/` rebuild succeeded for `1.2.0` with `docs/CLAUDE.md`, `docs/RELEASE_CHECKLIST.html`,
  `docs/articles/legacy/`, and stale unshipped reference/article pages removed.

### Remaining qualification scope

- No `1.2.0` git commit/tag, push, or jamovi library submission has been made yet.
- Desktop interactive acceptance (opening/saving/reopening `.omv` workbooks in jamovi `28.19.0.0`,
  dark/light themes, plot resizing, clipboard/PNG/PDF exports, and `multisurvival.events.js`
  live interaction), non-macOS platforms, and independent clinical validation remain open.
- The adjacent umbrella working tree continues to route `oddsratio` to `SurvivalT`, while this
  standalone `jsurvival` module ships `oddsratio` in `Survival`. Confirm intended module membership
  before running umbrella-driven full regeneration.

## Candidate 1.1.8 · 2026-12-01

The audit covered all nine analyses registered in `jamovi/0000.yaml`. The
reviewed source is the working tree based on `4271388` (`v1.1.7`) with the
1.1.8 changes. Statistical defaults and clinical cutoffs were retained. See
[NEWS](NEWS.md) for the changes and [Methods and reporting](vignettes/19-methods-and-reporting.Rmd)
for worked examples.

| Analysis | Main audit evidence |
| --- | --- |
| Single Arm Survival | Hand product-limit and cumulative-incidence calculations, event counts, person-time and reverse Kaplan–Meier follow-up. Corrected median wording. |
| Survival Analysis | Grouped Kaplan–Meier, RMST and Cox comparisons. Corrected explanations of the median and Cox model. The rebuilt LVI teaching data give a complete-case HR of 2.55 (95% CI 1.85–3.51). |
| Continuous Survival | Withholds unreliable Cox inference. With no event before RMST's horizon, retains the point estimate and explains unavailable uncertainty. Original fixtures produced near-zero Cox HRs with infinite limits and zero-width RMST intervals. |
| Multivariable Survival | Withholds estimates, performance and model-dependent outputs for failed Cox fits. Valid → failed → valid regression verifies clearing and recovery. Separate fixtures exercise converged and nonconverged Fine–Gray fits. |
| LASSO Cox | Refuses predictors entirely missing on rows eligible for fitting. Checks grouped CV fold scores for clipping in glmnet 5.0+, including exported R code. The boundary fixture's retained deviance matched uncapped Breslow calculations to within 2.67e-15. |
| Odds Ratio | The apparent C-statistic follows the selected event probability. A hand-ranked fixture gives 0.45, previously 0.55. Boundary likelihood ratios now label intervals unavailable under the log method. |
| Outcome Organizer | Refuses administrative truncation with a negative numeric cutoff. The original fixture exported a negative duration and changed an observed death to censoring. Save and restore checks verified that valid output disappears after invalidation and returns after correction. |
| DateTime Converter | Independent UTC, leap-day, Excel origin and Unix epoch checks. The teaching workbook saves separate ISO and Excel 1900-system analyses with integer previews. |
| Time Interval Calculator | Independent standardized duration, calendar anniversary and elapsed-hour checks. The saved workbook demonstrates both month bases with exported values. |

### Qualification evidence

- The shipped R source suite passed **1,827 assertions across 352 tests**, with
  zero failures, warnings or skips. Installed-namespace smoke found zero
  unresolved calls among 1,283 functions and methods. The test namespace audit
  found zero umbrella resolutions in 39 files. The release gate returned zero
  blockers and zero advisories. All 4,356 Turkish messages are translated.
  The final source tarball passed `R CMD build` and
  `R CMD check --no-manual --no-vignettes` with `Status: OK`.
- Final archive **`jsurvival_1.1.8.jmo`**, 51,561,652 bytes, macOS arm64,
  jamovi 28.17.0 and R 4.6.0. SHA-256
  `b58535215378b6d1e2e29f79d8704ca248bf31e83eb124bf55d745feb56d777e`.
  The archive passed CRC and matched all 1,283 source signatures and bodies.
  The bundled engine passed 86 cross-analysis comparisons, 40 focused regression
  assertions, 33 independent model and data-preparation checks and three
  administrative output lifecycle stages. The cross-analysis reference model
  used the same grouping factor under a plain column name for `survival` 3.8.6,
  while the module received its original spaced column name.
- All 11 workbooks passed CRC and 287 saved-output checks covering 15 analyses,
  22 cached figures, native teaching notes and argument values. Both catalog
  files and all 22 archive workbook copies match the source. Reopened the three
  revised workbooks in the desktop app. All 250 rows and 38 columns of the
  histopathology dataset retained their values and levels. Installed the 1.1.8
  archive and opened
  the updated Data Library entries. The LVI plot redrew after toggling the risk
  table, and the final DateTime workbook reopened with both component tables.
- The README R quick start and the R scripts extracted from all 14 vignettes
  passed. The online pkgdown site built and the revised article links resolved.

### Remaining qualification scope

- For the repeated hour at the end of daylight saving, DateTime Converter and
  Time Interval Calculator require an explicit UTC offset to distinguish the
  two possible local instants. Offset-free input may be interpreted as the later
  occurrence. The data-preparation guide shows the remedy.
- LASSO emits a warning if clipping occurs too early to retain the minimum
  two-value CV grid. Results in that condition require review. The verified
  grouped-deviance fixture had a usable prefix.
- The 1.1.8 standalone source includes Odds Ratio. The adjacent umbrella
  working tree currently routes Odds Ratio to `SurvivalT`. Verify the intended
  module membership before regenerating the standalone source from the umbrella.
- The desktop evidence covers macOS arm64 and the exercised workbook workflows.
  Full plot resizing, theme and clipboard/PDF/PNG export coverage, other
  platforms, and independent clinical validation remain open. No 1.1.8 source
  tag or library submission has been made.

## Evidence for 1.1.7 (2026-11-30 statistical review & repairs)

Four independent reviewers ran every analysis against external oracles (`survival`, `cmprsk`,
`survRM2`, `maxstat`, `rms`, `glmnet`, `riskRegression`, `logistf`, `glm`, hand 2x2 and date
fixtures). No displayed number was wrong; 1 HIGH, 3 MEDIUM and about 14 LOW defects in the text,
labels and edge-case handling around the numbers were fixed (see `NEWS.md` 1.1.7).

- **Regression file** `tests/testthat/test-jsurvival-audit-fixes-20261130.R`: 13 blocks, 33 expectations;
  on 1.1.6 12 of 13 blocks fail (the 13th is the no-regression guard), on 1.1.7 all pass.
- **Full shipped suite** (`testthat::test_local`, `Rscript --vanilla`, ClinicoPath not loaded): `340` tests,
  `1,775` expectations, `0` failures, `0` skips, `0` errors.
- **`R CMD build` + `R CMD check --no-manual --no-vignettes`:** `Status: OK` (tests and examples run).
- **Release gate:** `0 blocking, 0 advisory`. **Submodule smoke:** `PASS` (0 findings, 1,280 functions).
  **Test namespaces:** 32 files, 0 foreign resolutions. **Saved GUI examples:** `PASS: 252` checks.
- **Translations:** 20 new Turkish strings in the sibling and umbrella `tr.po`; `msgfmt -c` clean; 0 untranslated;
  `inst/i18n/*.json` rebuilt (4,349 entries).
- **Methods vignette** (`19-methods-and-reporting.Rmd`) re-rendered with its executable checks, including the new
  zero-event Cox example.
- **Candidate** `jsurvival_1.1.7.jmo` (macOS arm64, jamovi 28.17, R 4.6.0): 53,127,597 bytes, ZIP test OK,
  SHA-256 `0aeb6a687cb9ae91d58e17ec0cc720cd0fa0efb33f56e8c065fcdae4f2016115` (rebuilt after the `@keywords internal`
  documentation change; earlier build `f3ee34fa...44dc` is superseded). Installed into jamovi 28.17;
  the installed namespace reports 1.1.7 and carries the zero-event fix.
- **GUI check (jamovi 28.17 web client driven by Playwright):** Survival Analysis on a three-group cohort with a
  zero-event group: the Cox row for that group is blank with the "Hazard ratio not estimable" footnote, the other
  HR is unchanged (1.21, 0.57-2.60), and the zero-event warning shows. Not repeated in this round: dark theme,
  `.omv` save/reopen, plot resize and exports (engine-level checks above cover serialization, not desktop
  acceptance).
- **Website:** `Rscript _build_site.R` built `docs/` cleanly for 1.1.7 after the eight backend `*Class` help topics
  were marked `@keywords internal` (current pkgdown refused unindexed topics). Umbrella `jmvtools::prepare()` run;
  its `R/*.h.R` now carry 1.1.7.
- **Source tag:** `v1.1.7` points to `4271388`.

## Evidence after 2026-11-29 pre-release audit & repairs

- **Full shipped suite (`testthat::test_local` under `Rscript --vanilla`, `ClinicoPath` refused):**
  `327` tests, `1,742` passing assertions, `0` failures, `0` skips, `0` errors (`ClinicoPath loaded: FALSE`), including `53` new regression assertions in `tests/testthat/test-jsurvival-audit-fixes-20261129.R` covering all 9 analyses and shared helpers.
- **`R CMD build` + `R CMD check --no-manual --no-vignettes`:** **`Status: OK`** (0 errors, 0 warnings, 0 notes; installed size 5.2 MB).
- **Submodule smoke (`tools/submodule_smoke.R`):** **`PASS`** (`0` findings across `1,280` functions/methods).
- **Static release gate (`tools/release_gate.py`):** **`0 blocking, 0 advisory`** (`4,339` i18n msgids, `0` unused, `0` mismatched format specifiers; 100% Turkish `tr.po` coverage with `msgfmt -c` clean).
- **Test namespace audit (`tools/check_test_namespaces.R`):** `31` R test files, `0` foreign umbrella resolutions.
- **Saved GUI examples (`data-raw/validate-gui-examples.R`):** **`PASS: 252 saved-example checks`** across 10 `.omv` workbooks (13 analyses).
- **UI harness & compiled UI JS:** All 8 non-events panels passed `render_ui.sh` (`placeholder present = false; errors = undefined`); compiled `.jmo` UI JS verified `persistentItems: true` in both `multisurvival.js` and `survival.js` and `enable: "(!tint)"` in `survival.js`.
- **Documentation & vignettes:** Re-knitted `README.Rmd` -> `README.md`, rendered all 14 vignettes cleanly via `rmarkdown::render()`, and executed all README/vignette R code examples cleanly against live `jsurvival`.
- **Standalone `.jmo` candidate (`jsurvival_1.1.6_20261129.jmo`, macOS arm64, jamovi 28.17.0, R 4.6.0):**
  - Size: `51 MB`; ZIP CRC: **OK** (`No errors detected in compressed data`).
  - SHA-256: `f76e221a514a9dbc351aac5845212057cb3117e97d8a2ace82a482dd2aacc04c`.
  - Bundled R engine loaded directly from the extracted `.jmo` passed KM, multi-contrast Schoenfeld (`plot8`), spaced-name calibration, stratified risk-score refusal, and integer DateTime component preview checks with verified PNG outputs.
- **Source tag:** `v1.1.6` points to `01dd6ca`.

## Evidence after follow-up repairs (2026-11-08)

- Forest regression before repair: **6 PASS / 10 FAIL**. Repaired regression: **34 PASS**;
  a further **12 PASS** cover caption-layout restoration. No errors, warnings or skips.
- DateTime denominator regression: original **3 PASS / 9 FAIL**; repaired **12 PASS**.
  The table now names its common denominator and contains finite percentages.
- Full shipped suite: **1,141 PASS**, no failures/errors/warnings; two existing skips
  for helpers absent from jsurvival.
- Independent cross-analysis oracle against the final archive: **86/86 PASS**.
- Built-package check with tests and normal examples enabled: **Status: OK**
  (`--no-manual --no-vignettes`; standard example skip markers still apply).
- Installed-namespace smoke: zero findings over **1,252** functions/methods.
- Static release gate: zero blocking findings and zero advisories.
- Candidate/source identity: **1,252** matching functions/methods; archive CRC passed.
- Actual-archive engine: **35/35 adjusted-curve checks** and **34/34 forest checks**,
  including restored PNG identity, coefficient/CI/label agreement and style changes.
  DateTime native lifecycle and invalid/recovery checks: **12/12 PASS**.
- English/Turkish runtime catalogs agree with the final archive. README and the
  changed executable/reporting and clinician/interactions articles rendered.
- Desktop verification and its limits are recorded in the follow-up report. This
  evidence does not replace the complete matrix in item 6 or external clinical validation.

Candidate SHA-256: `7e66df987fddee16f9ee527481930625c11d212bffbebfa9f29f83ac839a156a`.
These results close R1, R2 and the DateTime presentation finding for the tested behavior; submission acceptance remains a
separate decision. No statistical defaults or clinical cutoffs changed.

## Library submission

1. Confirm that `DESCRIPTION` and `jamovi/0000.yaml` declare the same version.
   For an update, use a new version and keep earlier release tags attached to
   their original commits.
2. Verify the public source URL, license, maintainer/contact, English descriptions
   and Data Library entries. Check that the release commit excludes generated
   binaries and build directories.
3. Submit the source repository and release identifier through the module
   submission form. The maintainer must confirm the submission by email. The
   jamovi team builds the platform variants. A sideloaded `.jmo` is specific to
   its build platform and jamovi series.

[Official jamovi distribution instructions](https://dev.jamovi.org/tutorial/tuts0111-distributing-modules/)
