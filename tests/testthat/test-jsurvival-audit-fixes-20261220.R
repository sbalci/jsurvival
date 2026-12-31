# Regression tests for jsurvival 1.2.0 pre-release critical audit fixes (2026-12-20).

local({
  desc <- testthat::test_path("..", "..", "DESCRIPTION")
  pkg <- if (file.exists(desc)) {
    read.dcf(desc, fields = "Package")[1, 1]
  } else {
    testthat::testing_package()
  }
  if (length(pkg) != 1L || is.na(pkg) || !nzchar(pkg)) {
    stop("The package under test could not be determined.")
  }
  .af20_pkg <<- pkg
})

.af20_get <- function(name) {
  get(name, envir = asNamespace(.af20_pkg), inherits = FALSE)
}

test_that("survival withholds divergent complete-separation Cox HR and PH test", {
  df_sep <- data.frame(
    time = c(1:20, 21:40),
    status = rep(1, 40),
    grp = factor(rep(c("Early", "Late"), each = 20)),
    age = seq(40, 79)
  )
  survival_fn <- .af20_get("survival")
  r <- survival_fn(
    data = df_sep, elapsedtime = "time", outcome = "status", outcomeLevel = "1",
    dod = NULL, dooc = NULL, awd = NULL, awod = NULL,
    explanatory = "grp", ph_cox = TRUE, age_adjustment = TRUE, age_variable = "age",
    showSummaries = TRUE
  )
  cox_df <- r$coxTable$asDF
  hr_vals <- as.character(cox_df$HR_univariable)
  expect_false(any(grepl("0\\.00 \\(0\\.00-Inf", hr_vals)))
  expect_true(any(is.na(hr_vals) | !nzchar(hr_vals)))
  blank_row <- which(is.na(hr_vals) | !nzchar(hr_vals))[1]
  expect_identical(r$coxTable$getCell(rowNo = blank_row, col = "HR_univariable")$value, "")
  expect_match(r$cox_phTable$notes$unavailable$note, "withheld", ignore.case = TRUE)
  age_df <- r$ageAdjustedCoxTable$asDF
  expect_false(any(grepl("0\\.00 \\(0\\.00-Inf", as.character(age_df$hr_unadjusted))))
  expect_equal(age_df$n[1], "20")
})

test_that("survival allows DFS multievent without dod/dooc and rejects duplicate roles", {
  df_dfs <- data.frame(
    time = 1:24,
    status = factor(rep(c("AWD", "AWOD"), 12)),
    grp = factor(rep(c("A", "B"), each = 12))
  )
  survival_fn <- .af20_get("survival")
  r <- survival_fn(
    data = df_dfs, elapsedtime = "time", outcome = "status", outcomeLevel = NULL,
    explanatory = "grp", multievent = TRUE, dod = NULL, dooc = NULL,
    awd = "AWD", awod = "AWOD", analysistype = "dfs"
  )
  expect_true(r$medianTable$rowCount >= 2L)

  expect_error(
    survival_fn(
      data = df_dfs, elapsedtime = "time", outcome = "status", outcomeLevel = "AWD",
      dod = NULL, dooc = NULL, awd = NULL, awod = NULL,
      explanatory = "grp", age_adjustment = TRUE, age_variable = "time"
    ),
    "different variable"
  )
})

test_that("survival bootstrap slope withholds unstable near-null ratios", {
  set.seed(42)
  df_bs <- data.frame(
    time = rexp(100, 0.05),
    status = rbinom(100, 1, 0.5),
    grp = factor(rep(c("A", "B"), each = 50))
  )
  survival_fn <- .af20_get("survival")
  r <- survival_fn(
    data = df_bs, elapsedtime = "time", outcome = "status", outcomeLevel = "1",
    dod = NULL, dooc = NULL, awd = NULL, awod = NULL,
    explanatory = "grp", bootstrapValidation = TRUE, bootstrapValN = 100, seed = 42
  )
  bs_df <- r$bootstrapValidationTable$asDF
  slope_row <- bs_df[3, ]
  # Either withheld (NA) or bounded, never Cauchy-exploded (> 10 or < -10)
  if (is.finite(slope_row$corrected)) {
    expect_lt(abs(slope_row$corrected), 10)
  } else {
    expect_true(!is.null(r$bootstrapValidationTable$notes$slope_unstable))
  }
})

test_that("survival stratified calibration refuses horizon past shortest stratum", {
  set.seed(1)
  d_cal <- data.frame(
    time = c(rexp(40, 0.2), rexp(40, 0.02)),
    status = rep(1, 80),
    grp = factor(rep(c("A", "B"), 40)),
    st = factor(rep(c("ShortFU", "LongFU"), each = 40)),
    age = rnorm(80, 60, 10)
  )
  d_cal$status[d_cal$st == "ShortFU" & d_cal$time == max(d_cal$time[d_cal$st == "ShortFU"])] <- 0
  cal_t <- max(d_cal$time[d_cal$st == "ShortFU"]) + 10
  survival_fn <- .af20_get("survival")
  r <- survival_fn(
    data = d_cal, elapsedtime = "time", outcome = "status", outcomeLevel = "1",
    dod = NULL, dooc = NULL, awd = NULL, awod = NULL,
    explanatory = "grp", stratified_cox = TRUE, strata_variable = "st",
    age_adjustment = TRUE, age_variable = "age",
    calibration_curves = TRUE, calibration_timepoint = cal_t
  )
  expect_match(r$calibrationTable$notes$unavailable$note, "stratum", ignore.case = TRUE)
})

test_that("survival age-stratified calibration works without stratified_cox", {
  set.seed(7)
  d <- data.frame(
    time = rexp(100, 0.05),
    status = rbinom(100, 1, 0.7),
    grp = factor(rep(c("A", "B"), each = 50)),
    age = rnorm(100, 60, 12)
  )
  survival_fn <- .af20_get("survival")
  r <- survival_fn(
    data = d, elapsedtime = "time", outcome = "status", outcomeLevel = "1",
    dod = NULL, dooc = NULL, awd = NULL, awod = NULL,
    explanatory = "grp", age_adjustment = TRUE, age_variable = "age",
    age_stratified_cox = TRUE, calibration_curves = TRUE
  )
  expect_true(r$calibrationGroupTable$rowCount >= 2L)
  expect_match(r$calibrationTable$notes$model$note, "strata\\(age band\\)")
})

test_that("survival pairwise excludes 0-vs-0 event pairs from p.adjust", {
  set.seed(3)
  d_pw <- data.frame(
    time = rexp(90, 0.1),
    status = c(rep(0, 30), rep(0, 30), rbinom(30, 1, 0.7)),
    grp = factor(rep(c("A", "B", "C"), each = 30))
  )
  survival_fn <- .af20_get("survival")
  r <- survival_fn(
    data = d_pw, elapsedtime = "time", outcome = "status", outcomeLevel = "1",
    dod = NULL, dooc = NULL, awd = NULL, awod = NULL,
    explanatory = "grp", pw = TRUE, padjustmethod = "holm"
  )
  pw_df <- r$pairwiseTable$asDF
  zero_row <- pw_df[(pw_df$rowname == "B" & pw_df$name == "A") | (pw_df$rowname == "A" & pw_df$name == "B"), ]
  expect_true(nrow(zero_row) == 1L)
  expect_true(is.na(zero_row$value))
  z_idx <- which((pw_df$rowname == "B" & pw_df$name == "A") | (pw_df$rowname == "A" & pw_df$name == "B"))[1]
  expect_identical(r$pairwiseTable$getCell(rowNo = z_idx, col = "value")$value, "")
  expect_match(r$pairwiseTable$notes$zero_event_pair$note, "excluded", ignore.case = TRUE)
})

test_that("survival person-time retains zero-time groups and survival KM median prose is accurate", {
  d_pt0 <- data.frame(
    time = c(rep(0, 10), 1:20),
    status = c(rep(1, 5), rep(0, 5), rep(1, 10), rep(0, 10)),
    grp = factor(c(rep("ZeroTimeGrp", 10), rep("PosTimeGrp", 20)))
  )
  survival_fn <- .af20_get("survival")
  r <- survival_fn(
    data = d_pt0, elapsedtime = "time", outcome = "status", outcomeLevel = "1",
    dod = NULL, dooc = NULL, awd = NULL, awod = NULL,
    explanatory = "grp", person_time = TRUE, showSummaries = TRUE, showExplanations = TRUE
  )
  pt_df <- r$personTimeTable$asDF
  expect_true(any(grepl("ZeroTimeGrp", pt_df$interval)))
  expect_match(r$medianSurvivalExplanation$content, "earliest time at which the estimated survival probability reaches 50%", ignore.case = TRUE)
  expect_false(grepl("half of the patients had the event", r$clinicalInterpretationExplanation$content, ignore.case = TRUE))
})

test_that("singlearm retains discrete-visit competing-risk median and utils helpers are accurate", {
  d_disc <- data.frame(
    time = c(rep(5, 20), rep(10, 80)),
    status = factor(c(rep("DOD", 10), rep("DOOC", 10), rep("DOD", 50), rep("DOOC", 20), rep("AWOD", 10)))
  )
  singlearm_fn <- .af20_get("singlearm")
  r <- singlearm_fn(
    data = d_disc, elapsedtime = "time", outcome = "status", outcomeLevel = NULL,
    multievent = TRUE, dod = "DOD", dooc = "DOOC", awd = NULL, awod = "AWOD",
    analysistype = "compete"
  )
  expect_equal(r$medianTable$asDF$median[1], 10)

  # Explicit outcomeLevel = "1" on all-zero numeric 0/1 outcome
  df_zero <- data.frame(time = 1:20, status = rep(0, 20))
  r0 <- singlearm_fn(
    data = df_zero, elapsedtime = "time", outcome = "status", outcomeLevel = "1",
    dod = NULL, dooc = NULL, awd = NULL, awod = NULL
  )
  expect_equal(r0$medianTable$asDF$events[1], 0L)

  # .medianFollowUp fallback uses filtered time_u, not unfiltered time
  mfu <- .af20_get(".medianFollowUp")(c(1, 2, 3, 1000, 2000), c(0, 0, 0, NA, NA))
  expect_equal(mfu$n_total, 3L)
  expect_equal(mfu$value, 2)
})

test_that("multisurvival runs stratified Fine-Gray without survival attached", {
  set.seed(1)
  n <- 150
  df <- data.frame(
    time = rexp(n, 0.05),
    status = factor(sample(c("AWOD", "DOD", "DOOC"), n, TRUE)),
    grade = factor(sample(c("Low", "High"), n, TRUE)),
    stage = factor(sample(c("S1", "S2"), n, TRUE)),
    age = rnorm(n, 60, 10)
  )
  ms_fn <- .af20_get("multisurvival")
  r <- ms_fn(
    data = df, elapsedtime = "time", outcome = "status",
    outcomeLevel = NULL, multievent = TRUE, analysistype = "compete",
    dod = "DOD", dooc = "DOOC", awd = NULL, awod = "AWOD",
    explanatory = "grade", contexpl = "age",
    use_stratify = TRUE, stratvar = "stage",
    showNomogram = TRUE
  )
  expect_true(r$fittedTable$rowCount >= 2L)
})

test_that("multisurvival guards aliased interaction g-computation and expands 3-way marginality", {
  set.seed(2026)
  n <- 300
  df <- data.frame(
    time = rexp(n, 0.03),
    status = rbinom(n, 1, 0.6),
    age = rnorm(n, 60, 10),
    grade = factor(sample(c("Low", "High"), n, TRUE), levels = c("Low", "High")),
    tumor3 = factor(sample(c("G1", "G2", "G3"), n, TRUE), levels = c("G1", "G2", "G3"))
  )
  df <- df[!(df$grade == "High" & df$tumor3 == "G3"), ]
  ms_fn <- .af20_get("multisurvival")
  r_alias <- ms_fn(
    data = df, elapsedtime = "time", outcome = "status",
    outcomeLevel = NULL, dod = NULL, dooc = NULL, awd = NULL, awod = NULL,
    explanatory = c("grade", "tumor3"), contexpl = "age",
    interactions = list(c("grade", "tumor3")),
    ac = TRUE, adjexplanatory = "grade", ac_method = "average", ac_summary = TRUE,
    cutp = "12, 24"
  )
  expect_true(all(is.na(r_alias$adjustedSurvTable$asDF$atrisk)))   # one blank row and a note
  expect_match(r_alias$adjustedSurvTable$notes[["unavailable"]]$note, "unavailable")
  expect_match(r_alias$warnings$content, "aliased", ignore.case = TRUE)

  # 3-way interaction auto-expands lower-order 2-way terms
  df3 <- data.frame(
    time = rexp(200, 0.03),
    status = rbinom(200, 1, 0.7),
    age = rnorm(200, 60, 10),
    grade = factor(sample(c("Low", "High"), 200, TRUE), levels = c("Low", "High")),
    stage = factor(sample(c("S1", "S2"), 200, TRUE), levels = c("S1", "S2"))
  )
  r3 <- ms_fn(
    data = df3, elapsedtime = "time", outcome = "status",
    outcomeLevel = NULL, dod = NULL, dooc = NULL, awd = NULL, awod = NULL,
    explanatory = c("grade", "stage"), contexpl = "age",
    interactions = list(c("grade", "stage", "age")),
    ac = TRUE, adjexplanatory = "grade", ac_summary = TRUE
  )
  expect_match(r3$infoMessages$content, "Lower-order interaction terms added", fixed = TRUE)
  expect_true(r3$adjustedCoxTable$rowCount >= 7L)
})

test_that("survivalcont handles non-integer rownames, nominal cutoff, time==0 tree, and 0-event Cox", {
  set.seed(12)
  df <- survival::lung
  df$ev <- as.integer(df$status == 2)
  rownames(df) <- paste0("PAT_", seq_len(nrow(df)))
  opts <- .af20_get("survivalcontOptions")$new(
    elapsedtime = "time", outcome = "ev", contexpl = "age",
    outcomeLevel = NULL, dod = NULL, dooc = NULL, awd = NULL, awod = NULL,
    findcut = TRUE
  )
  opts$.__enclos_env__$private$..calculatedcutoff$.__enclos_env__$private$.value <- list(value = TRUE)
  a <- .af20_get("survivalcontClass")$new(options = opts, data = df)
  a$run()
  expect_equal(a$results$calculatedcutoff$.__enclos_env__$private$.measureTypes, "nominal")
  expect_false(any(is.na(a$results$calculatedcutoff$.__enclos_env__$private$.rowNums)))

  # time == 0 rows in tree cutoff method
  df0 <- data.frame(
    time = c(0, 0, rexp(120, 0.05)),
    ev = c(0, 1, rbinom(120, 1, 0.6)),
    x = rnorm(122)
  )
  sc_fn <- .af20_get("survivalcont")
  r_tree <- sc_fn(
    data = df0, elapsedtime = "time", outcome = "ev", contexpl = "x",
    outcomeLevel = NULL, dod = NULL, dooc = NULL, awd = NULL, awod = NULL,
    multiple_cutoffs = TRUE, cutoff_method = "tree", num_cutoffs = "two"
  )
  expect_match(r_tree$infoMessages$content, "Zero-time adjustment", fixed = TRUE)

  # 0-event cohort refused cleanly before Cox fit
  df_zero <- data.frame(time = 1:30, ev = rep(0, 30), x = rnorm(30))
  r_z <- sc_fn(
    data = df_zero, elapsedtime = "time", outcome = "ev", contexpl = "x",
    outcomeLevel = NULL, dod = NULL, dooc = NULL, awd = NULL, awod = NULL
  )
  expect_match(r_z$tCoxtext2$content, "No events occurred", ignore.case = TRUE)
})

test_that("oddsratio Firth handles colliding names, backtick levels, and character EPV", {
  set.seed(42)
  df_col <- data.frame(
    Tumor = factor(sample(c("None", "Grade"), 100, TRUE), levels = c("None", "Grade")),
    TumorGrade = rnorm(100)
  )
  df_col$y <- factor(
    rbinom(100, 1, plogis(2 * (df_col$Tumor == "Grade") - 1.5 * df_col$TumorGrade)),
    levels = c(0, 1), labels = c("No", "Yes")
  )
  or_fn <- .af20_get("oddsratio")
  r_col <- or_fn(
    data = df_col, explanatory = c("Tumor", "TumorGrade"), outcome = "y",
    outcomeLevel = "Yes", outcomeNegativeLevel = "No",
    predictorLevel = NULL, predictorNegativeLevel = NULL, usePenalized = TRUE
  )
  expect_true(r_col$fittedTable$rowCount >= 3L)

  # Literal backtick in level name
  set.seed(1)
  df_bt <- data.frame(
    y = factor(rbinom(60, 1, 0.5), levels = c(0, 1), labels = c("No", "Yes")),
    g = factor(sample(c("Normal", "5`UTR"), 60, TRUE), levels = c("Normal", "5`UTR"))
  )
  r_bt <- or_fn(
    data = df_bt, explanatory = "g", outcome = "y",
    outcomeLevel = "Yes", outcomeNegativeLevel = "No",
    predictorLevel = NULL, predictorNegativeLevel = NULL, usePenalized = TRUE
  )
  expect_equal(r_bt$fittedTable$rowCount, 2L)

  # Character predictor EPV calculation
  set.seed(1)
  df_ch <- data.frame(
    y = factor(rbinom(80, 1, 0.5), levels = c(0, 1), labels = c("No", "Yes")),
    ch = sample(c("A", "B", "C", "D", "E"), 80, replace = TRUE),
    lg = sample(c(TRUE, FALSE), 80, replace = TRUE),
    stringsAsFactors = FALSE
  )
  r_ch <- or_fn(
    data = df_ch, explanatory = c("ch", "lg"), outcome = "y",
    outcomeLevel = "Yes", outcomeNegativeLevel = "No",
    predictorLevel = NULL, predictorNegativeLevel = NULL
  )
  expect_match(r_ch$warnings$content, "EPV", ignore.case = TRUE)
})

test_that("lassocox handles non-integer rownames, logical predictors, and path_plot collisions", {
  set.seed(1)
  df <- data.frame(
    t = rexp(80, 0.1),
    s = factor(sample(c("Alive", "Dead"), 80, TRUE)),
    flag = sample(c(TRUE, FALSE), 80, TRUE),
    Stage = factor(sample(c("I", "II"), 80, TRUE), levels = c("I", "II")),
    `Stage: II (vs I)` = rnorm(80),
    check.names = FALSE
  )
  rownames(df) <- paste0("Pat_", seq_len(nrow(df)))
  opts <- .af20_get("lassocoxOptions")$new(
    elapsedtime = "t", outcome = "s", outcomeLevel = "Dead", censorLevel = "Alive",
    explanatory = c("flag", "Stage", "Stage: II (vs I)"),
    lambda = "lambda.min", showEncoding = TRUE, path_plot = TRUE
  )
  an <- .af20_get("lassocoxClass")$new(options = opts, data = df)
  expect_no_warning(an$run())
  rn_saved <- an$results$riskScore$.__enclos_env__$private$.rowNums
  expect_false(any(is.na(rn_saved)))
  enc <- an$results$encoding$asDF
  expect_match(enc$coding[enc$variable == "flag"], "Treatment", ignore.case = TRUE)
  paths <- an$results$path_plot$state$paths
  expect_equal(length(unique(paths$series_id)), 3L)
  expect_equal(length(unique(paths$column)), 3L)
})

test_that("dateshape, datetimeconverter, timeinterval, and outcomeorganizer fixes hold", {
  parse_dt <- .af20_get(".parseDateText")
  # ISO Z across year boundary and evening HHMM
  z1 <- parse_dt("2020-12-31T23:30:00Z", "ymd_hms", tz = "Europe/Istanbul")
  expect_false(is.na(z1))
  expect_equal(format(z1, "%Y-%m-%d", tz = "Europe/Istanbul"), "2021-01-01")
  z2 <- parse_dt("2020-01-15T143000Z", "ymd_hms", tz = "UTC")
  expect_false(is.na(z2))
  e1 <- parse_dt("03/11/20 1845", "dmy_hm", tz = "UTC")
  expect_false(is.na(e1))

  # .restoreLeadingZeros does not pad plain 3-4 digit integers
  rlz <- .af20_get(".restoreLeadingZeros")
  plain <- c("101", "202", "303", "1010")
  expect_identical(rlz(plain), plain)

  # Mixed pre-1970 / post-1973 Unix epoch timestamps under auto
  dtc_fn <- .af20_get("datetimeconverter")
  dob_unix <- as.numeric(as.POSIXct(
    c("1950-05-10", "1960-08-20", "1975-03-12", "1985-11-30"), tz = "UTC"))
  r_dob <- dtc_fn(data.frame(dob = dob_unix), datetime_var = "dob", datetime_format = "auto",
                  extract_year = TRUE)
  expect_equal(as.integer(r_dob$componentRows$asDF$column2), c(1950L, 1960L, 1975L, 1985L))

  # Manual text format on 6-digit packed numbers with typo does not become Excel serials
  r_man <- dtc_fn(data.frame(d = c(150120, 200320, 250420, 350120)),
                  datetime_var = "d", datetime_format = "dmy", extract_year = TRUE)
  yrs <- as.integer(r_man$componentRows$asDF$column2)
  expect_equal(sum(!is.na(yrs)), 3L)
  expect_true(all(yrs[!is.na(yrs)] == 2020L))

  # timeinterval strict T > L landmark & Unix epoch support
  ti_fn <- .af20_get("timeinterval")
  df_lm <- data.frame(
    dx = rep("2020-01-01", 5),
    fu = c("2020-04-01", "2020-07-01", "2020-07-01", "2021-01-01", "2021-07-01")
  )
  r_lm <- ti_fn(df_lm, dx_date = "dx", fu_date = "fu", time_format = "ymd",
                output_unit = "months", time_basis = "calendar",
                use_landmark = TRUE, landmark_time = 6, show_summary = TRUE)
  expect_match(r_lm$summary$content, "Number of observations: 2", fixed = TRUE)
  expect_match(r_lm$summary$content, "3 participant\\(s\\) excluded by landmark")

  df_ux <- data.frame(
    dx = as.numeric(as.POSIXct(c("2020-01-15", "2020-03-20", "2020-06-10", "2020-09-05"), tz = "UTC")),
    fu = as.numeric(as.POSIXct(c("2021-01-15", "2021-03-20", "2021-06-10", "2021-09-05"), tz = "UTC"))
  )
  r_ux <- ti_fn(df_ux, dx_date = "dx", fu_date = "fu", time_format = "auto", show_summary = TRUE)
  expect_match(r_ux$summary$content, "Number of observations: 4", fixed = TRUE)
  expect_match(r_ux$summary$content, "unix_epoch", fixed = TRUE)
  expect_match(r_ux$summary$content, "Mean time: 12", fixed = TRUE)

  # outcomeorganizer competing-risk hierarchy keeps at most one terminal death per patient
  oo_fn <- .af20_get("outcomeorganizer")
  df_h <- data.frame(
    id = c(1, 1, 2, 2, 3:10),
    st = factor(c("DOOC", "DOD", "DOD", "DOOC", "AWOD", "AWOD", "AWOD", "DOD", "DOOC", "AWD", "AWOD", "DOD")),
    fu = c(5, 10, 5, 10, 12, 14, 16, 18, 20, 22, 24, 26)
  )
  r_h <- oo_fn(df_h, outcome = "st", outcomeLevel = NULL, recurrenceLevel = NULL,
               patientID = "id", followupTime = "fu", analysistype = "compete",
               multievent = TRUE, dod = "DOD", dooc = "DOOC", awd = "AWD", awod = "AWOD",
               useHierarchy = TRUE, eventPriority = 1)
  vals_p1 <- r_h$addOutcome$.__enclos_env__$private$.values[[1L]][1:2]
  expect_true(sum(as.character(vals_p1) %in% c("Event", "Competing")) <= 1L)
})
