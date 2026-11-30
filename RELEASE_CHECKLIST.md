# jsurvival release qualification

The adjusted-curve model mismatch identified on 2026-11-08 has been
repaired. See `docs/audit/ADJUSTED_CURVES_FIX_20261108.md` for the
repair evidence and the earlier
`docs/audit/MODULE_AUDIT_REPORT_20261108-RELEASE.md` for the original
assessment. The review directory is gitignored; retain both reports with
the submission records. The interaction-forest repair and follow-up
evidence are recorded in `docs/audit/REMAINING_FIXES_20261108.md`.
Retain all reports with the submission records. Complete the remaining
desktop and website acceptance coverage before submission.

Ten teaching workbooks with thirteen GUI-configured analyses are in
`data/` and registered in the maintained datasets section of
`jamovi/0000.yaml`. All ten were reopened and saved in jamovi on
2026-11-18. See `GUI_EXAMPLES.md` for the 252 archive/numerical checks,
saved variants and remaining DateTime component preview issue. The
separately built examples candidate is described in that guide; verify
its bytes against the current source before distribution. The example
pass does not close the full desktop acceptance matrix below.

## Before submission

1.  Verify the repaired Survival Analysis adjusted curves on the final
    candidate. The curves and table share one fitted model, retaining
    baseline strata, age strata or both. Keep the independent
    baseline-hazard probability regressions and restored drawing-state
    checks green. Recalculate figures from earlier candidates.
2.  Verify the repaired interaction forests on the final candidate. Both
    styles show every fitted coefficient, its conditioning values,
    confidence interval and caption. Restore the caption layout with
    drawing state. A conditional main-effect HR is not an overall
    effect; an interaction coefficient is a ratio of HRs, not a subgroup
    HR.
3.  Make statistical repairs in the canonical ClinicoPath source and
    synchronize the sibling through the maintained distribution tooling.
    Verify parity after generation; do not hand-edit `.h.R`, `.Rd`,
    `NAMESPACE` or analysis registry entries in `0000.yaml`. Its
    module-owned datasets section is maintained with the dataset
    registration helper and preserved by `prepare()`.
4.  Rerun the shipped suite, affected numerical tests and the
    independent oracle on the final source. Run `R CMD build` and
    `R CMD check --no-manual --no-vignettes` on its tarball. Vignettes
    are excluded from the R tarball by this repository’s
    `.Rbuildignore`, so render the documentation separately. The
    2026-11-08 online build could not resolve `cloud.r-project.org`;
    retain a successful online build as a submission check. Distinguish
    executed examples from deliberately disabled illustrative chunks.
5.  Rebuild the candidate after any source repair. Record its SHA-256,
    platform and jamovi series; repeat archive/source and bundled-engine
    checks on that exact file. A matching version number alone does not
    identify an artifact.
6.  In the desktop app, test the final candidate with empty, valid and
    invalid inputs; change options and data; save and reopen `.omv`;
    resize plots; check light/dark themes; inspect copied tables and
    PNG/PDF exports. Record the app version and candidate digest. Engine
    serialization checks do not complete desktop acceptance.
7.  Recalculate older saved adjusted curves, interaction forests and
    DateTime parsing tables; cached output can still contain the former
    labels/percentages.
8.  Check metadata, NEWS, citations, dataset descriptions and bundled
    licenses again. Update website sources and confirm a normal online
    site build on the release checkout. Do not describe numerical
    agreement as external clinical validation.

## Evidence for 1.1.7 (2026-11-30 statistical review & repairs)

Four independent reviewers ran every analysis against external oracles
(`survival`, `cmprsk`, `survRM2`, `maxstat`, `rms`, `glmnet`,
`riskRegression`, `logistf`, `glm`, hand 2x2 and date fixtures). No
displayed number was wrong; 1 HIGH, 3 MEDIUM and about 14 LOW defects in
the text, labels and edge-case handling around the numbers were fixed
(see `NEWS.md` 1.1.7).

- **Regression file**
  `tests/testthat/test-jsurvival-audit-fixes-20261130.R`: 13 blocks, 33
  expectations; on 1.1.6 12 of 13 blocks fail (the 13th is the
  no-regression guard), on 1.1.7 all pass.
- **Full shipped suite**
  ([`testthat::test_local`](https://testthat.r-lib.org/reference/test_package.html),
  `Rscript --vanilla`, ClinicoPath not loaded): `340` tests, `1,775`
  expectations, `0` failures, `0` skips, `0` errors.
- **`R CMD build` + `R CMD check --no-manual --no-vignettes`:**
  `Status: OK` (tests and examples run).
- **Release gate:** `0 blocking, 0 advisory`. **Submodule smoke:**
  `PASS` (0 findings, 1,280 functions). **Test namespaces:** 32 files, 0
  foreign resolutions. **Saved GUI examples:** `PASS: 252` checks.
- **Translations:** 20 new Turkish strings in the sibling and umbrella
  `tr.po`; `msgfmt -c` clean; 0 untranslated; `inst/i18n/*.json` rebuilt
  (4,349 entries).
- **Methods vignette** (`19-methods-and-reporting.Rmd`) re-rendered with
  its executable checks, including the new zero-event Cox example.
- **Candidate** `jsurvival_1.1.7.jmo` (macOS arm64, jamovi 28.17, R
  4.6.0): 53,127,597 bytes, ZIP test OK, SHA-256
  `0aeb6a687cb9ae91d58e17ec0cc720cd0fa0efb33f56e8c065fcdae4f2016115`
  (rebuilt after the `@keywords internal` documentation change; earlier
  build `f3ee34fa...44dc` is superseded). Installed into jamovi 28.17;
  the installed namespace reports 1.1.7 and carries the zero-event fix.
- **GUI check (jamovi 28.17 web client driven by Playwright):** Survival
  Analysis on a three-group cohort with a zero-event group: the Cox row
  for that group is blank with the “Hazard ratio not estimable”
  footnote, the other HR is unchanged (1.21, 0.57-2.60), and the
  zero-event warning shows. Not repeated in this round: dark theme,
  `.omv` save/reopen, plot resize and exports (engine-level checks above
  cover serialization, not desktop acceptance).
- **Website:** `Rscript _build_site.R` built `docs/` cleanly for 1.1.7
  after the eight backend `*Class` help topics were marked
  `@keywords internal` (current pkgdown refused unindexed topics).
  Umbrella `jmvtools::prepare()` run; its `R/*.h.R` now carry 1.1.7.
- **Before submitting:** commit both repositories and tag `v1.1.7` on
  the jsurvival release commit (`v1.1.6` stays on `01dd6ca`).

## Evidence after 2026-11-29 pre-release audit & repairs

- **Full shipped suite
  ([`testthat::test_local`](https://testthat.r-lib.org/reference/test_package.html)
  under `Rscript --vanilla`, `ClinicoPath` refused):** `327` tests,
  `1,742` passing assertions, `0` failures, `0` skips, `0` errors
  (`ClinicoPath loaded: FALSE`), including `53` new regression
  assertions in `tests/testthat/test-jsurvival-audit-fixes-20261129.R`
  covering all 9 analyses and shared helpers.
- **`R CMD build` + `R CMD check --no-manual --no-vignettes`:**
  **`Status: OK`** (0 errors, 0 warnings, 0 notes; installed size 5.2
  MB).
- **Submodule smoke (`tools/submodule_smoke.R`):** **`PASS`** (`0`
  findings across `1,280` functions/methods).
- **Static release gate (`tools/release_gate.py`):**
  **`0 blocking, 0 advisory`** (`4,339` i18n msgids, `0` unused, `0`
  mismatched format specifiers; 100% Turkish `tr.po` coverage with
  `msgfmt -c` clean).
- **Test namespace audit (`tools/check_test_namespaces.R`):** `31` R
  test files, `0` foreign umbrella resolutions.
- **Saved GUI examples (`data-raw/validate-gui-examples.R`):**
  **`PASS: 252 saved-example checks`** across 10 `.omv` workbooks (13
  analyses).
- **UI harness & compiled UI JS:** All 8 non-events panels passed
  `render_ui.sh` (`placeholder present = false; errors = undefined`);
  compiled `.jmo` UI JS verified `persistentItems: true` in both
  `multisurvival.js` and `survival.js` and `enable: "(!tint)"` in
  `survival.js`.
- **Documentation & vignettes:** Re-knitted `README.Rmd` -\>
  `README.md`, rendered all 14 vignettes cleanly via
  [`rmarkdown::render()`](https://pkgs.rstudio.com/rmarkdown/reference/render.html),
  and executed all README/vignette R code examples cleanly against live
  `jsurvival`.
- **Standalone `.jmo` candidate (`jsurvival_1.1.6_20261129.jmo`, macOS
  arm64, jamovi 28.17.0, R 4.6.0):**
  - Size: `51 MB`; ZIP CRC: **OK**
    (`No errors detected in compressed data`).
  - SHA-256:
    `f76e221a514a9dbc351aac5845212057cb3117e97d8a2ace82a482dd2aacc04c`.
  - Bundled R engine loaded directly from the extracted `.jmo` passed
    KM, multi-contrast Schoenfeld (`plot8`), spaced-name calibration,
    stratified risk-score refusal, and integer DateTime component
    preview checks with verified PNG outputs.
- **Note on git tag & website:** Commit `01dd6ca` was already tagged
  `v1.1.6`; before submitting to the jamovi library, either re-tag
  `v1.1.6` or bump to `1.1.7`, and run `Rscript _build_site.R` to
  refresh the committed `docs/` site.

## Evidence after follow-up repairs (2026-11-08)

- Forest regression before repair: **6 PASS / 10 FAIL**. Repaired
  regression: **34 PASS**; a further **12 PASS** cover caption-layout
  restoration. No errors, warnings or skips.
- DateTime denominator regression: original **3 PASS / 9 FAIL**;
  repaired **12 PASS**. The table now names its common denominator and
  contains finite percentages.
- Full shipped suite: **1,141 PASS**, no failures/errors/warnings; two
  existing skips for helpers absent from jsurvival.
- Independent cross-analysis oracle against the final archive: **86/86
  PASS**.
- Built-package check with tests and normal examples enabled: **Status:
  OK** (`--no-manual --no-vignettes`; standard example skip markers
  still apply).
- Installed-namespace smoke: zero findings over **1,252**
  functions/methods.
- Static release gate: zero blocking findings and zero advisories.
- Candidate/source identity: **1,252** matching functions/methods;
  archive CRC passed.
- Actual-archive engine: **35/35 adjusted-curve checks** and **34/34
  forest checks**, including restored PNG identity, coefficient/CI/label
  agreement and style changes. DateTime native lifecycle and
  invalid/recovery checks: **12/12 PASS**.
- English/Turkish runtime catalogs agree with the final archive. README
  and the changed executable/reporting and clinician/interactions
  articles rendered.
- Desktop verification and its limits are recorded in the follow-up
  report. This evidence does not replace the complete matrix in item 6
  or external clinical validation.

Candidate SHA-256:
`7e66df987fddee16f9ee527481930625c11d212bffbebfa9f29f83ac839a156a`.
These results close R1, R2 and the DateTime presentation finding for the
tested behavior; submission acceptance remains a separate decision. No
statistical defaults or clinical cutoffs changed.

## Library submission

Once the remaining work is complete, follow the current [official jamovi
distribution
instructions](https://dev.jamovi.org/tutorial/tuts0111-distributing-modules/).
Provide the source repository and release identifier to the jamovi team.
A sideloaded `.jmo` is specific to its build platform and jamovi series;
the library team builds the supported variants. No submission or
external message was sent by this review.
