# Run with Rscript --vanilla against an installed jsurvival, or use the R
# runtime shipped with jamovi and put the extracted module on its library path.
# Only synthetic, locally constructed inputs are used.
suppressPackageStartupMessages(library(jsurvival))
cat("Checking", find.package("jsurvival"), as.character(packageVersion("jsurvival")), "\n")
stopifnot(!"ClinicoPath" %in% loadedNamespaces())

# Integer times with tied events and censoring. Integrate the left-hand steps
# up to month 6. Reconstruct G-rho scores with the finite-population correction.
check_survival <- function() {
  run <- function(f, d, ...) {
    terms <- switch(f,
      survival = list(explanatory = "g"),
      survivalcont = list(contexpl = "x"),
      list()
    )
    do.call(getExportedValue("jsurvival", f), c(list(
      data = d, elapsedtime = "t",
      outcome = "s", outcomeLevel = "1", dod = NULL, dooc = NULL, awd = NULL, awod = NULL,
      showSummaries = TRUE
    ), terms, list(...)))
  }
  set.seed(36)
  d <- data.frame(t = sample(1:10, 140, TRUE), g = factor(sample(c("A", "B"), 140, TRUE)),
    x = rnorm(140), s = factor(sample(0:1, 140, TRUE)), age = rep(c(40, 55), 70))
  d$evt <- as.numeric(d$s == "1")
  km <- function(z, h = 1:10) {
    risk <- vapply(h, function(u) sum(z$t >= u), 0)
    event <- vapply(h, function(u) sum(z$t == u & z$evt == 1), 0)
    stopifnot(all(risk > 0))
    cumprod(1 - event / risk)
  }
  ok <- 0
  cmp <- function(a, b, label, tol = 1e-9) {
    error <- max(abs(a - b))
    cat(label, "n", length(a), "max error", error, "\n")
    stopifnot(length(a) > 0, length(a) == length(b), is.finite(error), error < tol)
    ok <<- ok + length(a)
  }
  a <- run("singlearm", d, cutp = "1,3,6", person_time = TRUE, time_intervals = "3,6")
  cmp(a$survTable$asDF$surv, km(d)[c(1, 3, 6)], "whole KM")
  b <- run("survival", d,
    cutp = "1,3,6", weightedLogRank = TRUE, rmst_analysis = TRUE, rmst_tau = 6,
    age_adjustment = TRUE, age_variable = "age", age_standardization = TRUE,
      age_standardization_method = "direct"
  )
  cmp(b$survTable$asDF$surv, unlist(lapply(split(d, d$g), function(z) km(z)[c(1, 3, 6)])),
    "group KM")
  cmp(b$rmstTable$asDF$rmst, sapply(split(d, d$g), function(z) 1 + sum(km(z)[1:5])), "group RMST")
  score <- function(rho) {
    obs <- var <- 0
    s <- 1
    for (t in 1:10) {
      at <- d$t >= t
      a <- d$g == "A"
      e <- d$t == t & d$evt == 1
      n <- sum(at)
      k <- sum(e)
      pa <- sum(a & at) / n
      obs <- obs + (sum(a & e) - pa * k) * s^rho
      var <- var + pa * (1 - pa) * k * (n - k) / (n - 1) * s^(2 * rho)
      s <- s * (1 - k / n)
    }
    obs^2 / var
  }
  cmp(b$weightedLogRankTable$asDF$chisq, vapply(c(0, 0.5, 1), score, 0), "G-rho hand sums")
  bands <- split(d, d$age)
  direct <- sapply(levels(d$g), function(g) sum(vapply(bands, function(z)
     sum(z$t) * sum(z$evt[z$g == g]) / sum(z$t[z$g == g]), 0)) / sum(d$t) * 100)
  cmp(b$ageStandardizationTable$asDF$smr, direct, "direct standardized")
  indir <- run("survival", d, age_adjustment = TRUE, age_variable = "age",
    age_standardization = TRUE)
  expected <- sapply(levels(d$g), function(g) sum(vapply(bands, function(z)
     sum(z$t[z$g == g]) * sum(z$evt) / sum(z$t), 0)))
  cmp(indir$ageStandardizationTable$asDF$smr, round(tapply(d$evt, d$g, sum) / expected, 3),
    "indirect SMR")
  pt <- a$personTimeTable$asDF
  cmp(pt$person_time, c(sum(d$t), sum(pmin(d$t, 3)), sum(pmax(pmin(d$t, 6) - 3, 0)),
    sum(pmax(d$t - 6, 0))), "person time")
  cmp(pt$events, c(sum(d$evt), sum(d$evt[d$t <= 3]), sum(d$evt[d$t > 3 & d$t <= 6]),
    sum(d$evt[d$t > 6])), "event counts")
  cc <- run("survivalcont", d, findcut = TRUE, cutp = "1,3,6", rmst_analysis = TRUE, rmst_tau = 6)
  z <- split(d, ifelse(d$x > cc$rescutTable$asDF$cutpoint, "high", "low"))
  cmp(cc$survTable$asDF$surv, unlist(lapply(z, function(k) km(k)[c(1, 3, 6)])), "cutpoint KM")
  cmp(cc$rmstTable$asDF$rmst, sapply(z, function(k) 1 + sum(km(k)[1:5])), "cutpoint RMST")
  cat("PASS", ok, "scalar comparisons\n")

  stopifnot(ok == 34L)
}

# No tied times. Optimize the Cox partial likelihood from explicit risk sets
# and rank every comparable pair. The seeded LASSO fixture has all coefficients
# active, so the penalized score equations have ordinary signed derivatives.
check_models <- function() {
  set.seed(20261225)
  n <- 180L
  a <- rnorm(n)
  z <- factor(sample(c("A", "B", "C"), n, TRUE))
  t <- rexp(n, 0.03 * exp(a * .55 + .6 * (z == "C")))
  s <- rbinom(n, 1, .74)
  d <- data.frame(t, s, a, z, b = sample(c("No", "Yes"), n, TRUE), diag = factor(sample(c("No",
    "Yes"), n, TRUE)))
  d$b <- factor(d$b)
  m <- jsurvival::multisurvival(
    data = d, elapsedtime = "t", outcome = "s", outcomeLevel = "1",
    dod = NULL, dooc = NULL, awd = NULL, awod = NULL,
    explanatory = "z", contexpl = "a", ac = TRUE, adjexplanatory = "z",
    ac_summary = TRUE, calculateRiskScore = TRUE, show_survmetrics = TRUE,
    survmetrics_timepoints = "12, 23"
  )
  x <- model.matrix(~ z + a, d)[, -1]
  risksets <- outer(d$t[d$s == 1], d$t, "<=")
  score <- function(b) {
    eta <- drop(x %*% b)
    colSums(x[d$s == 1, ] - (risksets %*% (x * exp(eta))) / drop(risksets %*% exp(eta)))
  }
  f <- function(b) {
    eta <- drop(x %*% b)
    sum(log(drop(risksets %*% exp(eta))) - eta[d$s == 1])
  }
  fit <- optim(rep(0, 3), f, function(b) -score(b), method = "BFGS", hessian = TRUE,
    control = list(reltol = 1e-14))
  stopifnot(fit$convergence == 0L)
  p <- 2 * pnorm(-abs(fit$par / sqrt(diag(solve(fit$hessian)))))
  lhs <- m$adjustedCoxTable$asDF
  cat("Cox:", exp(fit$par), "expected p", p, "reported", lhs$Pvalue, "\n")
  reported_hr <- lhs$hr
  stopifnot(length(reported_hr) == 3L, max(abs(reported_hr - exp(fit$par))) < 1e-5,
            max(abs(lhs$Pvalue - p)) < 1e-5)
  compare <- function(eta) {
    idx <- which(outer(d$t, d$t, "<") & d$s == 1, arr.ind = TRUE)
    mean((eta[idx[, 1]] > eta[idx[, 2]]) + .5 * (eta[idx[, 1]] == eta[idx[, 2]]))
  }
  ci <- compare(drop(x %*% fit$par))
  cat("Cox C", ci, m$survMetricsTable$asDF$value[1], "\n")
  stopifnot(abs(ci - m$survMetricsTable$asDF$value[1]) < 1e-8)
  l <- jsurvival::lassocox(
    data = d, elapsedtime = "t", outcome = "s", outcomeLevel = "1", censorLevel = "0",
    explanatory = c("z", "a"), lambda = "lambda.min", nfolds = 5,
    showReproducibility = TRUE
  )
  b <- l$coefficients$asDF$coefficient
  lam <- as.numeric(l$reproducibility$asDF$value[1])
  stopifnot(length(b) == ncol(x), all(is.finite(b)), all(b != 0))
  sds <- sqrt(colMeans(sweep(x, 2, colMeans(x))^2))
  resid <- score(b) / n / sds - lam * sign(b)
  cat("LASSO lambda", lam, "scaled residual", resid, "\n")
  stopifnot(max(abs(resid)) < 1e-4)
  cat("LASSO C", compare(drop(x %*% b)), l$performance$asDF$value, "\n")
  stopifnot(round(compare(drop(x %*% b)), 3) == as.numeric(l$performance$asDF$value))
  o <- jsurvival::oddsratio(
    data = d, outcome = "b", outcomeLevel = "Yes", outcomeNegativeLevel = "No",
    explanatory = c("z", "a"), diagnosticPredictor = "diag", predictorLevel = "Yes",
    predictorNegativeLevel = "No", showNomogram = TRUE
  )
  p <- glm(b ~ z + a, data = d, family = binomial())
  or <- exp(coef(p))[-1]
  obs <- as.numeric(o$fittedTable$asDF$multi_or)
  obs <- obs[is.finite(obs)]
  cat("OR", or, "reported", obs, "\n")
  stopifnot(length(obs) == length(or), all(abs(obs - or) < 1e-6))
  pp <- fitted(p)
  AUC <- mean(outer(pp[d$b == "Yes"], pp[d$b == "No"], ">"))
  cat("Logistic C", AUC, "\n")
  stopifnot(grepl(as.character(round(AUC, 3)), o$text2$content, fixed = TRUE))
  tp <- sum(d$diag == "Yes" & d$b == "Yes")
  fp <- sum(d$diag == "Yes" & d$b == "No")
  fn <- sum(d$diag == "No" & d$b == "Yes")
  tn <- sum(d$diag == "No" & d$b == "No")
  cat("Observed TP FP FN TN", tp, fp, fn, tn, "\n")
  stopifnot(grepl(sprintf("TP: %d, FP: %d, FN: %d, TN: %d", tp, fp, fn, tn),
    o$diagnosticMetrics$content, fixed = TRUE))
  cat("PASS\n")
}

# Check status/time pairs before fitting a survival model. Compute calendar
# anniversaries from the first and last day of each month in base R.
check_preparation <- function() {
  out <- function(x) x$.__enclos_env__$private$.values[[1L]]
  total <- 0L
  verify <- function(label, obs, ref) {
    err <- if (is.numeric(ref)) max(c(0, abs(obs - ref)), na.rm = TRUE) else NA
    ok <- isTRUE(all.equal(obs, ref, check.attributes = FALSE, tolerance = 1e-9))
    cat(label, "n=", length(ref), if (ok) "PASS" else "FAIL", "maxerr", err, "\n")
    if (!ok) {
      bad <- which(is.na(ref) != is.na(obs) | (if (is.numeric(ref)) abs(obs - ref) >
        1e-8 else obs != ref))
      print(utils::head(data.frame(i = bad, ref = ref[bad], obs = obs[bad])))
      stop(label)
    }
    total <<- total + length(ref)
  }
  # Synthetic status fixture spanning each patient, censor and missing boundary.
  d <- expand.grid(
    status = c("DOD", "DOOC", "AWD", "AWOD", NA), rec = c("Y", "N", NA),
    fu = c(0, 2, 3, 4, 6, NA), cut = c(2, 3, 5, NA), stringsAsFactors = FALSE
  )
  d$status <- factor(d$status)
  d$rec <- factor(d$rec)
  for (endpoint in c("os", "cause", "compete", "dfs", "pfs", "rfs", "ttp")) {
    has_rec <- endpoint %in% c("dfs", "pfs", "rfs", "ttp")
    r <- do.call(outcomeorganizer, list(
      data = d, outcome = "status", outcomeLevel = NULL, recurrenceLevel = if (has_rec) "Y",
      recurrence = if (has_rec) "rec", analysistype = endpoint, multievent = TRUE, dod = "DOD",
        dooc = "DOOC", awd = "AWD", awod = "AWOD",
      followupTime = "fu", adminCensoring = TRUE, adminDate = "cut", diagnostics = TRUE
    ))
    os <- d$status == "DOD" | d$status == "DOOC"
    status <- switch(endpoint,
      os = as.integer(os),
      cause = as.integer(d$status == "DOD"),
      compete = ifelse(d$status == "DOD", 1, ifelse(d$status == "DOOC", 2, 0)),
      ttp = as.integer(d$rec == "Y"),
      as.integer(os | d$rec == "Y")
    )
    status[!is.na(status) & !is.na(d$fu) & !is.na(d$cut) & d$fu > d$cut] <- 0L
    got <- out(r$addOutcome)
    if (endpoint == "compete") got <- match(as.character(got), c("Censored", "Event",
      "Competing")) - 1L
    verify(paste(endpoint, "codes"), got, status)
    verify(paste(endpoint, "times"), out(r$addAdminTime),
           ifelse(is.na(d$cut), d$fu, pmin(d$fu, d$cut)))
  }
  # Calendar anniversaries constructed independently via base R month endpoints.
  anniv <- function(s, n) {
    lt <- as.POSIXlt(s, tz = "UTC")
    month <- lt$mon + n
    y <- lt$year + 1900 + month %/% 12
    mo <- month %% 12 + 1
    start <- as.Date(sprintf("%04d-%02d-01", y, mo))
    last <- as.Date(sprintf("%04d-%02d-01", y + (mo == 12), mo %% 12 + 1)) - 1
    pmin(start + lt$mday - 1, last)
  }
  s <- rep(as.Date(c("2019-01-31", "2020-01-31", "2019-08-30", "2020-02-29", "2019-07-29",
    "2020-06-12")), each = 1001)
  e <- s + rep(0:1000, times = 6)
  lt <- as.POSIXlt(s)
  le <- as.POSIXlt(e)
  n <- (le$year - lt$year) * 12 + le$mon - lt$mon
  n <- n - (anniv(s, n) > e)
  cal <- n + as.numeric(e - anniv(s, n)) / as.numeric(anniv(s, n + 1) - anniv(s, n))
  for (basis in c("calendar", "standardized")) {
    r <- timeinterval(data.frame(a = s, b = e), dx_date = "a", fu_date = "b",
      time_format = "ymd", output_unit = "months", time_basis = basis)
    verify(basis, out(r$calculated_time), if (basis ==
      "calendar") cal else as.numeric(e - s) / 30.4375)
  }
  # Excel epochs and leap years use base R nominal dates in UTC.
  for (o in c("1899-12-30", "1904-01-01")) {
    x <- c(61, 365, 40000, 45000.5, 46021.25)
    fmt <- if (o == "1899-12-30") "excel_serial" else "excel_serial_1904"
    r <- datetimeconverter(data.frame(day = x), datetime_var = "day", datetime_format = fmt,
      timezone = "UTC")
    verify(
      fmt, as.character(r$conversionRows$asDF[[3L]]),
      base::format(as.POSIXct(x * 86400, origin = o, tz = "UTC"), "%Y-%m-%d %H:%M:%S")
    )
  }
  cat("TOTAL", total, "\n")

  stopifnot(total == 17062L)
}

check_survival()
check_models()
check_preparation()
