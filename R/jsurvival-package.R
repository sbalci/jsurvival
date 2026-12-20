#' \code{jsurvival}
#'
#' @title jsurvival: Survival Module of 'ClinicoPath' for 'jamovi'
#'
#' @description Time-to-event analysis for clinicopathological research in
#' 'jamovi' and R: Kaplan-Meier estimates, log-rank tests, Cox regression,
#' competing-risk cumulative incidence, cut-off analysis of continuous markers,
#' multivariable and LASSO Cox models, odds ratios, and preparation of dates
#' and outcomes for survival analysis. Part of the ClinicoPath suite.
#'
#' @details The nine analyses included in \code{jsurvival} are
#' \code{\link{singlearm}}, \code{\link{survival}}, \code{\link{survivalcont}},
#' \code{\link{multisurvival}}, \code{\link{lassocox}}, \code{\link{oddsratio}},
#' \code{\link{outcomeorganizer}}, \code{\link{datetimeconverter}}, and
#' \code{\link{timeinterval}}.
#'
#' For more documentation, see the
#' \href{https://www.serdarbalci.com/jsurvival/}{jsurvival website}.
#'
#' @docType package
#' @aliases jsurvival jsurvival-package
#' @name jsurvival-package
#' @importFrom jmvcore .
#' @importFrom Matrix rowSums
#' @importFrom graphics par
#' @importFrom grid gpar
#' @importFrom patchwork wrap_plots
#' @importFrom splines ns
#' @importFrom tools toTitleCase
#' @importFrom stats as.formula binomial complete.cases glm pchisq pnorm predict qbeta qnorm quantile rexp rlnorm runif
#' @importFrom utils install.packages
"_PACKAGE"
