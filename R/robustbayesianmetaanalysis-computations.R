# Robust Bayesian meta-analysis computations.
#
# Extracts pooled, intercept, heterogeneity, and marginal-means summaries from
# the fitted RoBMA objects and converts them into the JASP row format.

.robmaProbs                         <- function(options) {
  return(.5 + c(-1, 1) * options[["confidenceIntervalsLevel"]] / 2)
}

.robmaSummarizeDraws                <- function(draws, options) {
  return(c(
    mean   = mean(draws),
    median = stats::median(draws),
    lCi    = unname(stats::quantile(draws, .robmaProbs(options)[1])),
    uCi    = unname(stats::quantile(draws, .robmaProbs(options)[2]))
  ))
}

.robmaWithLocalSeed                 <- function(seed, expr) {

  # evaluates 'expr' with a fixed seed and restores the previous random number generator state
  oldSeed <- if (exists(".Random.seed", envir = globalenv(), inherits = FALSE)) get(".Random.seed", envir = globalenv())
  on.exit(if (is.null(oldSeed)) rm(".Random.seed", envir = globalenv()) else assign(".Random.seed", oldSeed, envir = globalenv()))

  set.seed(seed)
  return(expr)
}

.robmaFormatEstimate                <- function(estimate, options, returnRaw = FALSE) {

  # return for the plotting function: requires different post-formatting
  if (returnRaw)
    return(estimate)

  estimate <- data.frame(estimate)

  # apply effect size transformation
  if (options[["transformEffectSize"]] != "none")
    estimate[, c("mean", "median", "lCi", "uCi", "lPi", "uPi")] <- do.call(
      .maGetEffectSizeTransformationOptions(options[["transformEffectSize"]]),
      list(estimate[, c("mean", "median", "lCi", "uCi", "lPi", "uPi")]))

  # remove non-requested columns
  estimate <- estimate[, c(
    "par", "mean", "median",
    if (options[["confidenceIntervals"]]) c("lCi", "uCi"),
    if (options[["predictionIntervals"]]) c("lPi", "uPi")
  )]

  return(as.list(estimate))
}

.robmaComputePooledEffect           <- function(fit, options, conditional, returnRaw = FALSE) {

  # the pooled effect is adjusted for publication bias and averages over the observed moderator levels
  estimate <- try(summary(RoBMA::pooled_effect(
    fit,
    probs       = .robmaProbs(options),
    conditional = conditional
  )), silent = TRUE)

  if (!jaspBase::isTryError(estimate)) {
    estimate <- list(
      par    = gettext("Pooled effect"),
      mean   = estimate[1, "Mean"],
      median = estimate[1, "Median"],
      lCi    = estimate[1, 3],
      uCi    = estimate[1, 4],
      lPi    = estimate[1, 5],
      uPi    = estimate[1, 6]
    )
    return(.robmaFormatEstimate(estimate, options, returnRaw))
  }

  # RoBMA cannot always compute the exact quantiles of the model-averaged predictive mixture
  # (e.g., meta-regressions averaging over models without heterogeneity),
  # the prediction interval is then summarized from the posterior predictive samples of a new true effect
  # (generated with a fixed seed so that all outputs of the same fit report the same interval)
  draws <- .robmaWithLocalSeed(if (isTRUE(options[["setSeed"]])) options[["seed"]] else 1, list(
    location   = stats::predict(fit, newdata = TRUE, type = "terms",    bias_adjusted = TRUE, conditional = conditional, quiet = TRUE),
    prediction = stats::predict(fit, newdata = TRUE, type = "estimate", bias_adjusted = TRUE, conditional = conditional, quiet = TRUE)
  ))
  location   <- .robmaSummarizeDraws(as.vector(draws[["location"]]),   options)
  prediction <- .robmaSummarizeDraws(as.vector(draws[["prediction"]]), options)

  estimate <- list(
    par    = gettext("Pooled effect"),
    mean   = location[["mean"]],
    median = location[["median"]],
    lCi    = location[["lCi"]],
    uCi    = location[["uCi"]],
    lPi    = prediction[["lCi"]],
    uPi    = prediction[["uCi"]]
  )
  estimate <- .robmaFormatEstimate(estimate, options, returnRaw)
  attr(estimate, "predictionIntervalFromSamples") <- TRUE

  return(estimate)
}

.robmaComputeInterceptEffect        <- function(fit, options, conditional, returnRaw = FALSE) {

  # the standardized meta-regression intercept corresponds to the adjusted effect
  # (with centered factor contrasts and standardized continuous predictors) tested by the effect component
  fitSummary <- summary(
    fit,
    probs                     = c(.robmaProbs(options)[1], .5, .robmaProbs(options)[2]),
    standardized_coefficients = TRUE,
    conditional               = conditional
  )[[if (conditional) "estimates_mods_conditional" else "estimates_mods"]]

  # e.g., conditional on the effect component of a model without an alternative effect hypothesis
  if (!"intercept" %in% rownames(fitSummary) || !is.finite(fitSummary["intercept", "Mean"]))
    stop(gettext("No posterior samples remain after conditioning."), call. = FALSE)

  estimate <- list(
    par    = .robmaComponentNames("effect", options),
    mean   = fitSummary["intercept", "Mean"],
    median = fitSummary["intercept", 4],
    lCi    = fitSummary["intercept", 3],
    uCi    = fitSummary["intercept", 5],
    lPi    = NA,
    uPi    = NA
  )

  return(.robmaFormatEstimate(estimate, options, returnRaw))
}

.robmaComputeHeterogeneity          <- function(fit, options, conditional) {

  if (!conditional) {
    estimates <- RoBMA::summary_heterogeneity(fit, probs = .robmaProbs(options))[["estimates"]]
    estimates <- data.frame(
      mean   = estimates[["Mean"]],
      median = estimates[["Median"]],
      lCi    = estimates[[3]],
      uCi    = estimates[[4]],
      row.names = rownames(estimates)
    )
    return(estimates)
  }

  # conditional heterogeneity is summarized from the posterior draws assuming the presence of heterogeneity
  # (relative heterogeneity measures are available only for the model-averaged posterior distribution)
  tauDraws  <- as.vector(RoBMA::pooled_heterogeneity(fit, conditional = TRUE))
  estimates <- data.frame(rbind(
    tau  = .robmaSummarizeDraws(tauDraws,   options),
    tau2 = .robmaSummarizeDraws(tauDraws^2, options)
  ))

  if (options[["studyLevelMultilevel"]] != "") {
    fitSummary <- summary(
      fit,
      probs       = c(.robmaProbs(options)[1], .5, .robmaProbs(options)[2]),
      conditional = TRUE
    )[["estimates_conditional"]]
    estimates["rho", ] <- c(fitSummary["rho", "Mean"], fitSummary["rho", 4], fitSummary["rho", 3], fitSummary["rho", 5])
  }

  return(estimates)
}

.robmaComputeMarginalMeans          <- function(fit, options, conditional) {

  # extracts the already pre-computed marginal means from the fit objects
  object <- list()
  for (i in seq_along(fit)) {

    marginalMeans <- attr(fit[[i]], "marginalMeans")
    if (jaspBase::isTryError(fit[[i]]) || is.null(marginalMeans) || jaspBase::isTryError(marginalMeans))
      next

    estimate <- try(summary(
      marginalMeans,
      type  = if (conditional) "conditional" else "averaged",
      probs = c(.robmaProbs(options)[1], .5, .robmaProbs(options)[2]),
      logBF = options[["bayesFactorType"]] == "LogBF10",
      BF01  = options[["bayesFactorType"]] == "BF01"
    ), silent = TRUE)

    # summaries that RoBMA cannot compute are reported by the output builders
    if (jaspBase::isTryError(estimate)) {
      attr(object, "errors") <- c(attr(object, "errors"), stats::setNames(.maTryCleanErrorMessages(estimate), attr(fit[[i]], "subgroup")))
      next
    }

    # notes on unavailable Bayes factors are named by the marginal mean they concern
    warnings <- attr(estimate, "warnings")
    estimate <- data.frame(
      mean     = estimate[["Mean"]],
      median   = estimate[[4]],
      lCi      = estimate[[3]],
      uCi      = estimate[[5]],
      bf       = if ("inclusion_BF" %in% colnames(estimate)) as.numeric(estimate[["inclusion_BF"]]) else NA,
      bfBound  = if ("inclusion_BF" %in% colnames(estimate)) .robmaBfBound(estimate[["inclusion_BF"]]) else "",
      value    = rownames(estimate),
      subgroup = attr(fit[[i]], "subgroup")
    )
    attr(estimate, "warnings") <- warnings

    # apply effect size transformation
    if (options[["transformEffectSize"]] != "none")
      estimate[, c("mean", "median", "lCi", "uCi")] <- do.call(
        .maGetEffectSizeTransformationOptions(options[["transformEffectSize"]]),
        list(estimate[, c("mean", "median", "lCi", "uCi")]))

    object[[names(fit)[i]]] <- estimate
  }

  return(object)
}

.robmaSelectMarginalMeansRows       <- function(rows, variable) {
  # the adjusted estimate is labeled 'intercept'; the levels of a variable are labeled 'variable[level]'
  if (variable %in% c("", "intercept"))
    return(rows[rows == "intercept"])
  return(rows[startsWith(rows, paste0(variable, "["))])
}

.robmaSelectMarginalMeans           <- function(marginalMeans, variable) {

  marginalMeans <- marginalMeans[marginalMeans[["value"]] %in% .robmaSelectMarginalMeansRows(marginalMeans[["value"]], variable), , drop = FALSE]

  # the levels are displayed without the variable name
  if (!variable %in% c("", "intercept"))
    marginalMeans[["value"]] <- substr(marginalMeans[["value"]], nchar(variable) + 2, nchar(marginalMeans[["value"]]) - 1)

  return(marginalMeans)
}

.robmaComputeMarginalMeansVariable  <- function(fit, options, selectedVariable, conditional) {

  if (jaspBase::isTryError(fit[[1]]))
    return(NULL)

  computedMarginalMeans <- .robmaComputeMarginalMeans(fit, options, conditional)
  if (length(computedMarginalMeans) == 0)
    return(NULL)
  computedMarginalMeans <- computedMarginalMeans[[1]]

  computedMarginalMeans <- .robmaSelectMarginalMeans(computedMarginalMeans, selectedVariable)
  computedMarginalMeans[["est"]] <- computedMarginalMeans[["mean"]]

  if (!options[["confidenceIntervals"]])
    computedMarginalMeans <- computedMarginalMeans[, !colnames(computedMarginalMeans) %in% c("lCi", "uCi"), drop = FALSE]

  return(computedMarginalMeans)
}
