# Robust Bayesian meta-analysis model fitting.
#
# Builds the RoBMA call shared by the fit and the R-code output, fits the
# models, and caches the marginal means used by the output builders.

.robmaFitFunction             <- function(options) {

  return(switch(
    options[["analysis"]],
    "RoBMA" = if (.robmaHasPublicationBias(options)) "RoBMA" else "BMA",
    "NoBMA" = "BMA",
    "BiBMA" = "BMA.glmm"
  ))
}

.robmaMeasure                 <- function(options) {

  if (options[["analysis"]] == "BiBMA")
    return("OR")

  return(switch(
    options[["effectSizeMeasure"]],
    "SMD"      = "SMD",
    "fishersZ" = "ZCOR",
    "logOR"    = "OR",
    "logRR"    = "RR",
    "logHR"    = "HR",
    "RD"       = "RD",
    "general"  = "GEN"
  ))
}

.robmaFitArguments            <- function(options, dataset = NULL) {

  # the arguments are kept unevaluated (column names, formulas, and prior calls)
  # 'dataset = NULL' creates the arguments for the R-code output
  arguments <- list()

  # data
  if (options[["analysis"]] == "BiBMA") {
    arguments[["ai"]]  <- as.name(options[["successesGroup1"]])
    arguments[["n1i"]] <- as.name(options[["sampleSizeGroup1"]])
    arguments[["ci"]]  <- as.name(options[["successesGroup2"]])
    arguments[["n2i"]] <- as.name(options[["sampleSizeGroup2"]])
  } else {
    arguments[["yi"]]  <- as.name(options[["effectSize"]])
    arguments[["sei"]] <- as.name(options[["effectSizeStandardError"]])
  }
  if (.maIsMetaregression(options))
    arguments[["mods"]]    <- .maGetFormula(options[["effectSizeModelTerms"]], TRUE)
  if (options[["studyLevelMultilevel"]] != "")
    arguments[["cluster"]] <- as.name(options[["studyLevelMultilevel"]])
  arguments[["data"]]      <- if (is.null(dataset)) as.name("dataset") else dataset
  arguments[["measure"]]   <- .robmaMeasure(options)

  if (.robmaFitFunction(options) == "RoBMA")
    arguments[["effect_direction"]] <- options[["modelExpectedDirectionOfTheEffect"]]

  # prior distributions
  arguments <- c(arguments, attr(options, "priors"))

  # sampling settings
  arguments[["chains"]]  <- options[["advancedMcmcChains"]]
  arguments[["adapt"]]   <- options[["advancedMcmcAdaptation"]]
  arguments[["burnin"]]  <- options[["advancedMcmcBurnin"]]
  arguments[["sample"]]  <- options[["advancedMcmcSamples"]]
  arguments[["thin"]]    <- options[["advancedMcmcThin"]]
  arguments[["autofit"]] <- options[["autofit"]]
  if (options[["autofit"]]) {
    arguments[["autofit_control"]] <- as.call(list(
      as.name("set_autofit_control"),
      max_Rhat      = if (options[["advancedAutofitRHat"]])        options[["advancedAutofitRHatTarget"]],
      min_ESS       = if (options[["advancedAutofitEss"]])         options[["advancedAutofitEssTarget"]],
      max_error     = if (options[["advancedAutofitMcmcError"]])   options[["advancedAutofitMcmcErrorTarget"]],
      max_SD_error  = if (options[["advancedAutofitMcmcErrorSd"]]) options[["advancedAutofitMcmcErrorSdTarget"]],
      max_time      = if (options[["advancedAutofitMaximumFittingTime"]]) list(
        time = options[["advancedAutofitMaximumFittingTimeTarget"]],
        unit = options[["advancedAutofitMaximumFittingTimeTargetUnit"]]
      ),
      sample_extend = options[["advancedAutofitExtendSamples"]]
    ))
  }
  if (options[["setSeed"]])
    arguments[["seed"]] <- .getSeedJASP(options)

  return(arguments)
}

.robmaEvalArguments           <- function(arguments) {
  # constructs the prior and control objects; data columns stay as names evaluated within 'data'
  return(lapply(arguments, function(x) {
    if (is.call(x) && !inherits(x, "formula"))
      return(eval(x, envir = asNamespace("RoBMA")))
    return(x)
  }))
}

.robmaFitModelFun             <- function(dataset, options, subgroupName) {
  # --------------------------------------------------------------------------------- #
  # the call is shared with the R-code output via '.robmaFitArguments'                #
  # --------------------------------------------------------------------------------- #

  fitArguments <- .robmaEvalArguments(.robmaFitArguments(options, dataset))
  fitArguments[["silent"]]  <- TRUE
  fitArguments[["is_JASP"]] <- TRUE
  if (subgroupName != gettext("Full dataset"))
    fitArguments[["is_JASP_prefix"]] <- subgroupName

  fit <- try(do.call(getExportedValue("RoBMA", .robmaFitFunction(options)), fitArguments))

  # add attributes
  attr(fit, "subgroup") <- paste0(subgroupName)
  attr(fit, "dataset")  <- dataset

  return(list(fit = fit))
}

.robmaResolvePriors           <- function(dataset, options) {

  # RoBMA resolves the default, informed, and custom prior distributions without fitting the model
  priorArguments <- .robmaEvalArguments(.robmaFitArguments(options, dataset))
  priorArguments[["only_priors"]] <- TRUE

  priorObject <- try(do.call(getExportedValue("RoBMA", .robmaFitFunction(options)), priorArguments))
  if (jaspBase::isTryError(priorObject))
    return(priorObject)

  return(priorObject[["priors"]])
}

.robmaAddMarginalMeans        <- function(jaspResults, options) {

  # the marginal means are shared by the marginal means tables, forest plot, and moderation figures
  if (!.maIsMetaregression(options) || !.robmaNeedsMarginalMeans(options) || !is.null(jaspResults[["marginalMeans"]]))
    return()

  # do not use .maExtractFit as all fits needs to be always updated because of forest plot
  fit <- jaspResults[["fit"]]$object
  if (length(fit) == 0 || (length(fit) == 1 && jaspBase::isTryError(fit[[1]][["fit"]])))
    return()

  marginalMeansState <- createJaspState()
  marginalMeansState$dependOn(.robmaDependencies)
  jaspResults[["marginalMeans"]] <- marginalMeansState

  startProgressbar(expectedTicks = length(fit), label = gettext("Estimating Marginal Means"))
  for (i in seq_along(fit)) {
    if (!jaspBase::isTryError(fit[[i]][["fit"]]))
      attr(fit[[i]][["fit"]], "marginalMeans") <- try(RoBMA::marginal_means(fit[[i]][["fit"]]))
    progressbarTick()
  }

  jaspResults[["fit"]]$object <- fit
  marginalMeansState$object   <- TRUE

  return()
}

.robmaNeedsMarginalMeans      <- function(options) {

  estimatedMarginalMeans <- options[["estimatedMarginalMeansEffectSize"]] &&
    (length(options[["estimatedMarginalMeansEffectSizeSelectedVariables"]]) > 0 || options[["estimatedMarginalMeansEffectSizeAddAdjustedEstimate"]])
  forestPlot             <- isTRUE(options[["forestPlotEstimatedMarginalMeans"]]) &&
    (length(options[["forestPlotEstimatedMarginalMeansSelectedVariables"]]) > 0 || isTRUE(options[["forestPlotEstimatedMarginalMeansAdjustedEffectSizeEstimate"]]))
  moderationPlot         <- options[["priorAndPosteriorPlotModeration"]] && options[["priorAndPosteriorPlotModerationEstimatedMarginalMeans"]]

  return(estimatedMarginalMeans || forestPlot || moderationPlot)
}
