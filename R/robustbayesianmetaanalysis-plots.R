# Robust Bayesian meta-analysis figures.
#
# Builds prior and posterior figures with the RoBMA plotting functions.

.robmaPriorAndPosteriorPlot              <- function(jaspResults, options, parameter) {

  # section container
  priorAndPosteriorPlotContainer <- .robmaExtractPriorAndPosteriorPlotContainer(jaspResults)

  # plot container
  if (!is.null(priorAndPosteriorPlotContainer[[parameter]]))
    return()

  fit <- .maExtractFit(jaspResults, options)

  # stop on error
  if (is.null(fit) || (length(fit) == 1 && jaspBase::isTryError(fit[[1]])))
    return()

  # dispatch options
  # (the weight function and PET-PEESE figures always show the model-averaged posterior distribution)
  conditional <- options[["priorAndPosteriorPlotType"]] == "conditional"
  if (parameter == "pooledEffect") {
    tempTitle        <- if (.maIsMetaregression(options)) .robmaComponentNames("effect", options) else gettext("Pooled Effect")
    tempPosition     <- 1
    tempFunction     <- .robmaPriorAndPosteriorPlotEstimateFun
    tempDependencies <- "priorAndPosteriorPlotEffectSize"
  } else if (parameter == "heterogeneity") {
    tempTitle        <- gettext("Heterogeneity")
    tempPosition     <- 2
    tempFunction     <- .robmaPriorAndPosteriorPlotEstimateFun
    tempDependencies <- "priorAndPosteriorPlotHeterogeneity"
  } else if (parameter == "moderation") {
    tempTitle        <- if (options[["priorAndPosteriorPlotModerationEstimatedMarginalMeans"]]) gettext("Moderation: Estimated Marginal Means") else gettext("Moderation")
    tempPosition     <- 3
    tempFunction     <- .robmaPriorAndPosteriorPlotModerationFun
    tempDependencies <- c("priorAndPosteriorPlotModeration", "priorAndPosteriorPlotModerationEstimatedMarginalMeans")
    fit              <- list(fit) # trick to forward the fit to a further dispatch later
  } else if (parameter == "weightFunction") {
    tempTitle        <- gettext("Weight Function")
    tempPosition     <- 4
    tempFunction     <- .robmaPriorAndPosteriorPlotEstimateFun
    tempDependencies <- c("priorAndPosteriorPlotWeightFunction", "priorAndPosteriorPlotWeightFunctionRescaleXAxis")
    conditional      <- FALSE
  } else if (parameter == "petPeese") {
    tempTitle        <- gettext("PET-PEESE")
    tempPosition     <- 5
    tempFunction     <- .robmaPriorAndPosteriorPlotEstimateFun
    tempDependencies <- "priorAndPosteriorPlotPetPeese"
    conditional      <- FALSE
  }

  if (conditional)
    tempTitle <- gettextf("Conditional %1$s", tempTitle)

  # create individual plots for each subgroup
  if (options[["subgroup"]] == "" || parameter == "moderation") {

    tempPlot       <- do.call(tempFunction, list(fit = fit[[1]], options = options, parameter = parameter))
    tempPlot$title <- tempTitle
    tempPlot$dependOn(c(.robmaDependencies, tempDependencies))
    tempPlot$position <- tempPosition
    priorAndPosteriorPlotContainer[[parameter]] <- tempPlot

  } else {

    # create the output container
    tempPlot       <- createJaspContainer()
    tempPlot$title <- tempTitle
    tempPlot$dependOn(c(.robmaDependencies, tempDependencies))
    tempPlot$position <- tempPosition
    priorAndPosteriorPlotContainer[[parameter]] <- tempPlot

    for (i in seq_along(fit)) {
      tempPlot[[names(fit)[i]]]          <- do.call(tempFunction, list(fit = fit[[i]], options = options, parameter = parameter))
      tempPlot[[names(fit)[i]]]$title    <- gettextf("Subgroup: %1$s", attr(fit[[i]], "subgroup"))
      tempPlot[[names(fit)[i]]]$position <- i
    }

  }

  return()
}

.robmaPriorAndPosteriorPlotEstimateFun   <- function(fit, options, parameter, moderator = NULL) {

  # create plot
  tempPlot <- createJaspPlot(
    width  = if (!parameter %in% c("pooledEffect", "heterogeneity")) 500 else 400,
    height = 320)

  if (jaspBase::isTryError(fit)) {
    tempPlot$setError(.maTryCleanErrorMessages(fit))
    return(tempPlot)
  }

  prior       <- options[["priorAndPosteriorPlotIncludePriorDistribution"]]
  conditional <- options[["priorAndPosteriorPlotType"]] == "conditional"
  xLabel      <- switch(
    parameter,
    "pooledEffect"   = if (.maIsMetaregression(options)) .robmaComponentNames("effect", options) else gettext("Pooled Effect"),
    "heterogeneity"  = gettext("Heterogeneity"),
    "weightFunction" = gettext("P-Value"),
    "petPeese"       = gettext("Standard Error"),
    "moderation"     = if (options[["priorAndPosteriorPlotModerationEstimatedMarginalMeans"]]) gettext("Estimated Marginal Mean") else .maVariableNames(moderator, options[["predictors"]])
  )

  # the axis titles are passed to the RoBMA plotting functions (which set them as the scale names)
  # (the meta-regression intercept is shown on the standardized predictor scale, i.e., the adjusted effect, as in the tables)
  p <- try(switch(
    parameter,
    "pooledEffect"   = plot(fit, parameter = "mu",  prior = prior, conditional = conditional, plot_type = "ggplot", xlab = xLabel, standardized_coefficients = TRUE),
    "heterogeneity"  = plot(fit, parameter = "tau", prior = prior, conditional = conditional, plot_type = "ggplot", xlab = xLabel),
    "weightFunction" = RoBMA::plot_weightfunction(fit, rescale_p_values = options[["priorAndPosteriorPlotWeightFunctionRescaleXAxis"]], prior = prior, plot_type = "ggplot", xlab = xLabel, main = ""),
    "petPeese"       = RoBMA::plot_pet_peese(fit, prior = prior, plot_type = "ggplot", xlab = xLabel, ylab = gettext("Effect Size"), main = ""),
    "moderation"     = if (options[["priorAndPosteriorPlotModerationEstimatedMarginalMeans"]]) {
      plot(attr(fit, "marginalMeans"), parameter = moderator, type = if (conditional) "conditional" else "averaged", prior = prior, plot_type = "ggplot", xlab = xLabel)
    } else {
      plot(fit, parameter = moderator, prior = prior, conditional = conditional, plot_type = "ggplot", xlab = xLabel)
    }
  ))

  if (jaspBase::isTryError(p)) {
    tempPlot$setError(.maTryCleanErrorMessages(p))
    return(tempPlot)
  }

  if (isTRUE(attr(p, "sec_axis")))
    p <- p + jaspGraphs::geom_rangeframe(sides = "blr") + jaspGraphs::themeJaspRaw(legend.position = "right", legend.title = ggplot2::element_blank()) + ggplot2::theme(
      axis.title.y.right = ggplot2::element_text(vjust = 3.25),
      plot.margin        = ggplot2::margin(t = 3, r = 12, b = 0, l = 1))
  else
    p <- p + jaspGraphs::geom_rangeframe(sides = "bl") + jaspGraphs::themeJaspRaw(legend.position = "right", legend.title = ggplot2::element_blank())

  tempPlot$plotObject <- p

  return(tempPlot)
}

.robmaPriorAndPosteriorPlotModerationFun <- function(fit, options, parameter) {

  moderators          <- .robmaModeratorTerms(options)
  moderationContainer <- createJaspContainer()

  for (j in seq_along(moderators)) {

    moderator <- moderators[j]

    # create individual plots for each subgroup
    if (options[["subgroup"]] == "") {

      tempPlot       <- .robmaPriorAndPosteriorPlotEstimateFun(fit = fit[[1]], options = options, parameter = parameter, moderator = moderator)
      tempPlot$title <- .maVariableNames(moderator, options[["predictors"]])
      tempPlot$position <- j
      moderationContainer[[moderator]] <- tempPlot

    } else {

      # create the output container
      tempPlot       <- createJaspContainer()
      tempPlot$title <- .maVariableNames(moderator, options[["predictors"]])
      tempPlot$position <- j
      moderationContainer[[moderator]] <- tempPlot

      for (i in seq_along(fit)) {
        tempPlot[[names(fit)[i]]]          <- .robmaPriorAndPosteriorPlotEstimateFun(fit = fit[[i]], options = options, parameter = parameter, moderator = moderator)
        tempPlot[[names(fit)[i]]]$title    <- gettextf("Subgroup: %1$s", attr(fit[[i]], "subgroup"))
        tempPlot[[names(fit)[i]]]$position <- i
      }

    }
  }

  return(moderationContainer)
}
