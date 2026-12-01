# Interaction terms in Multivariable Survival Analysis

## When to use this

Use a **Treatment × Biomarker** interaction when the question is whether
the treatment hazard ratio varies across biomarker levels. The Cox model
is `Surv(time, event) ~ Treatment * Biomarker`. The interaction measures
effect modification on the log-hazard scale. Any causal interpretation
depends on the study design and its assumptions.

Stratification allows a separate baseline hazard for each stratum. The
other coefficients are shared unless the model specifies their
variation. When the research question concerns a treatment-by-biomarker
contrast, use the interaction coefficient and report absolute outcome
estimates separately.

## Building an interaction term in the GUI

1.  Assign variables to **Explanatory Variables** and/or **Continuous
    Explanatory Variable** as usual - these become the main effects in
    the Cox model.
2.  Open the **Interaction Terms** section (collapsed by default). It
    lists every variable already chosen as a main effect as an available
    predictor.
3.  Select two (or more) of those variables and use the transfer button
    to cross them into a term, exactly like jamovi’s regression/ANOVA
    Model Terms builders.

Because only variables already selected as main effects can be crossed,
the builder enforces the **marginality (hierarchy) principle** by
construction - you cannot add `Treatment:Biomarker` without both
`Treatment` and `Biomarker` already present as main effects.

With two categorical variables, the first term is the focal effect and
the second is the moderator that defines the subgroups. With one
categorical variable and one continuous variable, the categorical
variable defines the subgroups. Read the table labels to confirm which
comparison is reported.

## What you get

**1. The standard outputs, extended.** Interaction terms appear as
additional rows in the main hazard-ratio table and in the forest plot,
alongside the main effects. Both forest styles use a coefficient display
for interaction models, retaining every fitted coefficient and its
confidence interval. Main-effect labels state the other terms’
reference/zero values. Interaction rows are labelled as ratios of hazard
ratios. Keep the caption, including warnings about conditioning values
outside the observed range, with exported figures.

**2. Interaction (Effect-Modification) Test.** A dedicated table with
one row per interaction coefficient: ratio of hazard ratios, 95% CI, and
its Wald p-value. A coefficient p-value assesses evidence against that
particular interaction coefficient being zero on the log-hazard scale.
It does not establish clinical benefit in a subgroup. For a term with
several coefficients, read the joint Wald test in the table note to
assess the interaction as a whole.

**3. Within-Subgroup Hazard Ratios.** For each two-way interaction whose
moderator is **categorical**, `multisurvival` relevels the data to each
moderator level in turn and refits the *same full* Cox model (all
covariates and interactions, unchanged), then reports the focal
variable’s hazard ratio within that subgroup. This gives the
fully-adjusted “HR for Treatment in Biomarker-positive patients” / “HR
for Treatment in Biomarker-negative patients” rows clinicians actually
want to read, computed from one coherent model rather than separate
subgroup-only fits.

## Limitations

- **Within-subgroup HRs need a categorical moderator.** A two-way
  interaction between two continuous variables has coefficient results
  in the effect-modification table. Its subgroup table has no discrete
  groups to display.
- **Within-subgroup HRs are computed for two-way interactions only.**
  Three-way and higher-order terms appear in the HR table and the
  effect-modification test, but are skipped for the subgroup breakdown.
- **Disabled in competing-risks (Fine-Gray) mode.** When Multiple Event
  Levels analysis is set to “Competing risks”, within-subgroup refits
  are disabled (weighted subdistribution refits are fragile); the output
  notes this and directs you to the interaction coefficient instead.
- Review convergence notices. The main model must yield estimable
  coefficients before adjusted results can be interpreted. A sparse
  subgroup can make a subgroup refit unstable.

## In R

The GUI builds exactly the Cox interaction model you would write
directly with the `survival` package:

\
[`library`](https://rdrr.io/r/base/library.html)`(`[`survival`](https://github.com/therneau/survival)`)`\
\
`# A minimal simulated trial: does Treatment benefit differ by Biomarker status?`\
[`set.seed`](https://rdrr.io/r/base/Random.html)`(``1``)`\
`n`` ``<-`` ``300`\
`dat`` ``<-`` `[`data.frame`](https://rdrr.io/r/base/data.frame.html)`(`\
`  Treatment ``=`` `[`factor`](https://rdrr.io/r/base/factor.html)`(`[`sample`](https://rdrr.io/r/base/sample.html)`(`[`c`](https://rdrr.io/r/base/c.html)`(``"Control"``, ``"Drug"``)``, ``n``, replace ``=`` ``TRUE``)``)``,`\
`  Biomarker ``=`` `[`factor`](https://rdrr.io/r/base/factor.html)`(`[`sample`](https://rdrr.io/r/base/sample.html)`(`[`c`](https://rdrr.io/r/base/c.html)`(``"Negative"``, ``"Positive"``)``, ``n``, replace ``=`` ``TRUE``)``)`\
`)`\
`lp`` ``<-`` `[`with`](https://rdrr.io/r/base/with.html)`(``dat``, ``-``0.1`` ``*`` ``(``Treatment`` ``==`` ``"Drug"``)`` ``+`\
`                 ``-``0.9`` ``*`` ``(``Treatment`` ``==`` ``"Drug"`` ``&`` ``Biomarker`` ``==`` ``"Positive"``)``)`\
`dat``$``time``  ``<-`` `[`rexp`](https://rdrr.io/r/stats/Exponential.html)`(``n``, rate ``=`` `[`exp`](https://rdrr.io/r/base/Log.html)`(``lp``)`` ``*`` ``0.1``)`\
`dat``$``event`` ``<-`` `[`rbinom`](https://rdrr.io/r/stats/Binomial.html)`(``n``, ``1``, ``0.8``)`\
\
`# Treatment (focal) x Biomarker (moderator): the interaction test`\
`fit`` ``<-`` `[`coxph`](https://rdrr.io/pkg/survival/man/coxph.html)`(`[`Surv`](https://rdrr.io/pkg/survival/man/Surv.html)`(``time``, ``event``)`` ``~`` ``Treatment`` ``*`` ``Biomarker``, data ``=`` ``dat``)`\
[`summary`](https://rdrr.io/r/base/summary.html)`(``fit``)`\
\
`# Within-subgroup HR for Treatment, computed the same way multisurvival does:`\
`# relevel Biomarker to each level and re-read the Treatment coefficient.`\
`fit_neg`` ``<-`` `[`coxph`](https://rdrr.io/pkg/survival/man/coxph.html)`(`[`Surv`](https://rdrr.io/pkg/survival/man/Surv.html)`(``time``, ``event``)`` ``~`` ``Treatment`` ``*`` `[`relevel`](https://rdrr.io/r/stats/relevel.html)`(``Biomarker``, ref ``=`` ``"Negative"``)``, data ``=`` ``dat``)`\
`fit_pos`` ``<-`` `[`coxph`](https://rdrr.io/pkg/survival/man/coxph.html)`(`[`Surv`](https://rdrr.io/pkg/survival/man/Surv.html)`(``time``, ``event``)`` ``~`` ``Treatment`` ``*`` `[`relevel`](https://rdrr.io/r/stats/relevel.html)`(``Biomarker``, ref ``=`` ``"Positive"``)``, data ``=`` ``dat``)`

`multisurvival`’s Interaction (Effect-Modification) Test table reports
the same HR/CI/p as the `Treatment:BiomarkerPositive` row of
`summary(fit)` above, and its Within-Subgroup Hazard Ratios table
reports the `TreatmentDrug` coefficient from each releveled refit.
