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

1.  Assign the main effects under **Explanatory Variables** and
    **Continuous Explanatory Variable**.
2.  Open **Interaction Terms**. **Available Predictors** lists the main
    effects.
3.  Select the predictors and use the transfer button to create the
    interaction. Keep both main effects for a two-way interaction. For
    higher-order terms, also include the relevant lower-order
    interactions.

With two categorical variables, the first term is the focal effect and
the second is the moderator that defines the subgroups. With one
categorical variable and one continuous variable, the categorical
variable defines the subgroups. Read the table labels to confirm which
comparison is reported.

## Try a three-level moderator

Open **Multivariable Survival: categorical and continuous predictors**
in the jsurvival Data Library. The saved analysis fits main effects in
150 simulated patients. On a copy, keep `age` and `marker` continuous
and add the `group × stage` interaction. Check that `group` is the focal
term, `stage` defines the subgroups, and the reference levels are
Control and stage I.

| Stage | Treatment vs Control HR | Ratio to the stage I HR |
|:------|------------------------:|------------------------:|
| I     |                   2.615 |           1 (reference) |
| II    |                   2.536 |                   0.970 |
| III   |                   1.696 |                   0.648 |

The main effect of `group` now describes stage I. The stage III
interaction row compares two HRs. Multiply the stage I HR by this ratio
to recover the stage III HR, allowing for rounding. For the confidence
interval, use **Within-Subgroup Hazard Ratios** because the estimates
are correlated.

In the interaction table note, the joint Wald test across both
interaction coefficients gives $`\chi^2(2) = 1.02`$, $`p = 0.601`$.
These data give little evidence that the group HR varies by stage.
Comparing the significance of the separate subgroup HRs cannot answer
that question. The simulated group labels carry no evidence about an
actual treatment.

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
variable’s hazard ratio within that subgroup. The refits use all
patients and preserve the shared effects of covariates outside the
interaction. If the focal predictor interacts with another variable too,
check the reference or zero value at which that variable is held fixed.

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

A simulated binary biomarker makes the ratio calculation easy to verify
using the `survival` package. The code specifies the reference levels.

``` r

library(survival)

# A minimal simulated trial: does Treatment benefit differ by Biomarker status?
set.seed(1)
n <- 300
dat <- data.frame(
  Treatment = factor(sample(c("Control", "Drug"), n, replace = TRUE),
                     levels = c("Control", "Drug")),
  Biomarker = factor(sample(c("Negative", "Positive"), n, replace = TRUE),
                     levels = c("Negative", "Positive"))
)
lp <- with(dat, -0.1 * (Treatment == "Drug") +
                 -0.9 * (Treatment == "Drug" & Biomarker == "Positive"))
dat$time  <- rexp(n, rate = exp(lp) * 0.1)
dat$event <- rbinom(n, 1, 0.8)

# Treatment (focal) x Biomarker (moderator): the interaction test
fit <- coxph(Surv(time, event) ~ Treatment * Biomarker, data = dat)
summary(fit)

# Within-subgroup HR for Treatment, computed the same way multisurvival does:
# relevel Biomarker to each level and re-read the Treatment coefficient.
fit_neg <- coxph(Surv(time, event) ~ Treatment * relevel(Biomarker, ref = "Negative"), data = dat)
fit_pos <- coxph(Surv(time, event) ~ Treatment * relevel(Biomarker, ref = "Positive"), data = dat)
hr_neg <- exp(coef(fit_neg)[["TreatmentDrug"]])
hr_pos <- exp(coef(fit_pos)[["TreatmentDrug"]])
ratio <- exp(coef(fit)[["TreatmentDrug:BiomarkerPositive"]])
c(negative = hr_neg, positive = hr_pos, ratio = ratio)
stopifnot(isTRUE(all.equal(hr_pos / hr_neg, ratio)))
```

Match the `TreatmentDrug:BiomarkerPositive` row in `summary(fit)` to the
**Interaction (Effect-Modification) Test**. The two exponentiated
`TreatmentDrug` coefficients correspond to **Within-Subgroup Hazard
Ratios**.
