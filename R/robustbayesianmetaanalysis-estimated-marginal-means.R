# Robust Bayesian estimated marginal means.
#
# Builds the estimated marginal means tables and the bubble plot data from the
# RoBMA marginal means and posterior predictions.

.robmaEstimatedMarginalMeans             <- function(jaspResults, options) {

  # so, this section is a bit complicated -- all in order to prevent updating of all subcomponents once a new variable is added/removed
  # the main container contains variable containers with the actual output tables
  # updating of the subtables is skipped unless one of the options specified here is checked:
  # .robmaGetEstimatedMarginalMeansOptions()

  # check whether the section should be created at all
  isReadyEffectSize <- (length(options[["estimatedMarginalMeansEffectSizeSelectedVariables"]]) > 0 || options[["estimatedMarginalMeansEffectSizeAddAdjustedEstimate"]]) &&
    (options[["estimatedMarginalMeansEffectSize"]])

  # disable BF tests if no model-averaging is performed
  if (!(options[["bayesianModelAveragingModerations"]] || options[["bayesianModelAveragingEffectSize"]]))
    options[["estimatedMarginalMeansEffectSizeTestAgainst0"]] <- FALSE

  # remove section if exists
  if (!isReadyEffectSize) {
    if (!is.null(jaspResults[["estimatedMarginalMeansContainer"]]))
      jaspResults[["estimatedMarginalMeansContainer"]] <- NULL

    return()
  }

  # create/extract section otherwise
  .robmaExtractEstimatedMarginalMeansContainer(jaspResults)

  # fill the section with EMM tables for each variables for the effect size
  .robmaEstimatedMarginalMeansFun(jaspResults, options)

  return()
}

.robmaEstimatedMarginalMeansFun          <- function(jaspResults, options) {

  # get the corresponding container
  estimatedMarginalMeansContainer <- jaspResults[["estimatedMarginalMeansContainer"]]

  # create/extract subsection container and meta-data
  if (!is.null(estimatedMarginalMeansContainer[["estimatedMarginalMeansContainer"]])) {
    tempContainer <- estimatedMarginalMeansContainer[["estimatedMarginalMeansContainer"]]
    tempMetaData  <- estimatedMarginalMeansContainer[["metaData"]]$object
  } else {
    # create the output container
    tempContainer <- createJaspContainer()
    tempContainer$position <- 1
    estimatedMarginalMeansContainer[["estimatedMarginalMeansContainer"]] <- tempContainer

    # create the container meta-data
    tempMetaDataState <- createJaspState()
    tempMetaDataState$dependOn(c("estimatedMarginalMeansEffectSize"))
    estimatedMarginalMeansContainer[["metaData"]] <- tempMetaDataState
    tempMetaData      <- list()
  }

  # extract the estimated marginal mean summary
  fit <- .maExtractFit(jaspResults, options)
  if (is.null(fit) || (length(fit) == 1 && jaspBase::isTryError(fit[[1]])))
    return()

  marginalMeans <- .robmaComputeMarginalMeans(fit, options, conditional = FALSE)
  if (options[["conditionalEstimates"]])
    marginalMeansConditional <- .robmaComputeMarginalMeans(fit, options, conditional = TRUE)

  # extract a list of already existing variables / to be created variables
  existingVariables <- tempMetaData[["existingVariables"]]
  selectedVariables <- vapply(options[["estimatedMarginalMeansEffectSizeSelectedVariables"]], function(x) .robmaModeratorTerm(options, x[["variable"]]), character(1))

  removeVariables <- setdiff(existingVariables, selectedVariables)
  addVariables    <- setdiff(selectedVariables, existingVariables)

  # get information about the output type
  makeEstimatedMarginalMeans <- options[["estimatedMarginalMeansEffectSize"]]

  # remove variables that are not selected anymore
  for (i in seq_along(removeVariables))
    tempContainer[[removeVariables[i]]] <- NULL

  # if no variables needs to be added, there is no need to reshuffle the order
  if ((length(addVariables) == 0 && length(existingVariables) == length(selectedVariables) && all(existingVariables == selectedVariables)) &&
      (!is.null(tempMetaData[["hasEstimatedMarginalMeans"]]) && tempMetaData[["hasEstimatedMarginalMeans"]] == makeEstimatedMarginalMeans) &&
      (!is.null(tempMetaData[["selectedOptions"]]) && identical(tempMetaData[["selectedOptions"]], .robmaGetEstimatedMarginalMeansOptions(options)))
  )
    return()

  # add adjusted estimate if requested
  if (options[["estimatedMarginalMeansEffectSizeAddAdjustedEstimate"]] && makeEstimatedMarginalMeans) {
    if (is.null(tempContainer[["adjustedEstimate"]])) {
      # with treatment or independent factor contrasts, the RoBMA intercept marginal mean is not an adjusted (averaged) estimate
      tempVariableContainer <- createJaspContainer(title = if (.robmaIsMetaregressionCentered(options)) gettext("Adjusted Estimate") else gettext("Intercept Estimate"))
      tempVariableContainer$position <- 0
      tempVariableContainer$dependOn("estimatedMarginalMeansEffectSizeAddAdjustedEstimate")
      tempContainer[["adjustedEstimate"]] <- tempVariableContainer
    }
    tempVariableContainer <- tempContainer[["adjustedEstimate"]]
    if (is.null(tempVariableContainer[["estimatedMarginalMeansTable"]]))
      .robmaEstimatedMarginalMeansTable(tempVariableContainer, fit, marginalMeans, options, "", conditional = FALSE)
    if (is.null(tempVariableContainer[["conditionalEstimatedMarginalMeansTable"]]) && options[["conditionalEstimates"]])
      .robmaEstimatedMarginalMeansTable(tempVariableContainer, fit, marginalMeansConditional, options, "", conditional = TRUE)
  }

  # reorder / add variables
  for (i in seq_along(selectedVariables)) {

    # get the variable container
    if (is.null(tempContainer[[selectedVariables[[i]]]])) {
      tempVariableContainer <- createJaspContainer(title = gsub(":", jaspBase::interactionSymbol, selectedVariables[[i]], fixed = TRUE))
      tempContainer[[selectedVariables[[i]]]] <- tempVariableContainer
    } else {
      tempVariableContainer <- tempContainer[[selectedVariables[[i]]]]
    }

    # if output was already created, just reorder the position
    tempVariableContainer$position <- i

    # add the missing outputs
    if (makeEstimatedMarginalMeans && is.null(tempVariableContainer[["estimatedMarginalMeansTable"]]))
      .robmaEstimatedMarginalMeansTable(tempVariableContainer, fit, marginalMeans, options, selectedVariables[[i]], conditional = FALSE)

    if (makeEstimatedMarginalMeans && is.null(tempVariableContainer[["conditionalEstimatedMarginalMeansTable"]]) && options[["conditionalEstimates"]])
      .robmaEstimatedMarginalMeansTable(tempVariableContainer, fit, marginalMeansConditional, options, selectedVariables[[i]], conditional = TRUE)
  }

  # re-write information about existing variables
  estimatedMarginalMeansContainer[["metaData"]]$object <- list(
    existingVariables         = selectedVariables,
    hasEstimatedMarginalMeans = makeEstimatedMarginalMeans,
    selectedOptions           = .robmaGetEstimatedMarginalMeansOptions(options)
  )

  return()
}

.robmaEstimatedMarginalMeansTable        <- function(variableContainer, fit, marginalMeans, options, selectedVariable, conditional) {

  estimatedMarginalMeansTable <- createJaspTable(if (conditional) gettext("Conditional Estimated Marginal Means") else gettext("Estimated Marginal Means"))
  estimatedMarginalMeansTable$position <- if (conditional) 2 else 1
  estimatedMarginalMeansTable$dependOn(c("estimatedMarginalMeansEffectSize", "estimatedMarginalMeansEffectSizeTestAgainst0", "transformEffectSize", "bayesFactorType",
                                         if (conditional) "conditionalEstimates"))
  variableContainer[[if (conditional) "conditionalEstimatedMarginalMeansTable" else "estimatedMarginalMeansTable"]] <- estimatedMarginalMeansTable

  # prepare table
  if (selectedVariable != "")
    estimatedMarginalMeansTable$addColumnInfo(name = "value", type = "string", title = gettext("Level"))
  .maAddSubgroupColumn(estimatedMarginalMeansTable, options)
  estimatedMarginalMeansTable$addColumnInfo(name = "mean",    type = "number", title = gettext("Mean"))
  estimatedMarginalMeansTable$addColumnInfo(name = "median",  type = "number", title = gettext("Median"))
  .maAddCiColumn(estimatedMarginalMeansTable, options)
  if (options[["estimatedMarginalMeansEffectSizeTestAgainst0"]])
    .robmaAddBfColumn(estimatedMarginalMeansTable, options)

  # report failed marginal means computations
  for (i in seq_along(fit)) {
    if (!jaspBase::isTryError(fit[[i]]) && jaspBase::isTryError(attr(fit[[i]], "marginalMeans")))
      estimatedMarginalMeansTable$addFootnote(symbol = gettext("Error:"), gettextf(
        "The marginal means computation for subgroup '%1$s' failed with the following error: %2$s",
        attr(fit[[i]], "subgroup"),
        .maTryCleanErrorMessages(attr(fit[[i]], "marginalMeans"))
      ))
  }

  # marginal means that could not be summarized
  marginalMeansErrors <- attr(marginalMeans, "errors")
  for (i in seq_along(marginalMeansErrors)) {
    estimatedMarginalMeansTable$addFootnote(symbol = gettext("Error:"), if (options[["subgroup"]] != "") {
      gettextf("The marginal means for subgroup '%1$s' could not be summarized: %2$s", names(marginalMeansErrors)[i], marginalMeansErrors[i])
    } else {
      gettextf("The marginal means could not be summarized: %1$s", marginalMeansErrors[i])
    })
  }

  # notes on the Bayes factors of the selected marginal means
  if (options[["estimatedMarginalMeansEffectSizeTestAgainst0"]]) {
    for (i in seq_along(marginalMeans)) {
      for (warning in .robmaMarginalMeansWarnings(attr(marginalMeans[[i]], "warnings"), selectedVariable))
        estimatedMarginalMeansTable$addFootnote(if (options[["subgroup"]] != "") gettextf("Subgroup '%1$s': %2$s", marginalMeans[[i]][["subgroup"]][1], warning) else warning)
    }
  }

  # get the estimate
  estimatedMarginalMeans <- .maSafeRbind(lapply(marginalMeans, .robmaSelectMarginalMeans, variable = selectedVariable))

  # add footnotes
  if ((is.null(estimatedMarginalMeans) || nrow(estimatedMarginalMeans) == 0) && length(marginalMeansErrors) == 0)
    estimatedMarginalMeansTable$addFootnote(gettext("The marginal means are not available (e.g., conditional marginal means of a component without an alternative hypothesis)."))
  if (!is.null(estimatedMarginalMeans)) {
    estimatedMarginalMeansMessages <- .maEstimatedMarginalMeansMessages(options, "effectSize", anyNA(estimatedMarginalMeans[, colnames(estimatedMarginalMeans) %in% c("mean", "median", "lCi", "uCi")]))
    # RoBMA averages only across factors with mean difference or orthonormal contrasts
    if (!.robmaIsMetaregressionCentered(options))
      estimatedMarginalMeansMessages[1] <- gettext("The marginal means are evaluated at the mean of the remaining continuous predictors and averaged across the levels of the remaining factors with mean difference or orthonormal contrasts; factors with treatment contrasts are fixed at their reference level and factors with independent contrasts are omitted.")
    for (i in seq_along(estimatedMarginalMeansMessages))
      estimatedMarginalMeansTable$addFootnote(estimatedMarginalMeansMessages[i])
  }
  if (conditional)
    estimatedMarginalMeansTable$addFootnote(gettext("Conditional estimates are based on models assuming the presence of a given component."))
  if (options[["estimatedMarginalMeansEffectSizeTestAgainst0"]])
    .robmaAddBfBoundFootnotes(estimatedMarginalMeansTable, estimatedMarginalMeans, if (selectedVariable == "") NULL else "value", options)

  # set data
  estimatedMarginalMeans <- .maSafeOrderAndSimplify(estimatedMarginalMeans, "value", options)
  estimatedMarginalMeansTable$setData(.robmaDropHelperColumns(estimatedMarginalMeans))
  estimatedMarginalMeansTable$showSpecifiedColumnsOnly <- TRUE

  return()
}

.robmaMarginalMeansWarnings              <- function(warnings, selectedVariable) {

  # RoBMA prefixes the notes on individual marginal means with 'mu_<marginal mean>: '
  warnings <- unique(as.character(warnings))
  if (length(warnings) == 0)
    return(NULL)

  # (BayesTools writes the ':' of interaction terms as '__xXx__')
  hasRow <- grepl("^mu_[^:]+: ", warnings)
  rows   <- ifelse(hasRow, gsub("__xXx__", ":", sub("^mu_([^:]+): .*$", "\\1", warnings), fixed = TRUE), "")
  text   <- ifelse(hasRow, sub("^mu_[^:]+: ", "", warnings), warnings)
  keep   <- !hasRow | rows %in% .robmaSelectMarginalMeansRows(rows, selectedVariable)

  # notes on the levels of a variable are labeled by the level
  if (!selectedVariable %in% c("", "intercept")) {
    level        <- substr(rows, nchar(selectedVariable) + 2, nchar(rows) - 1)
    text[hasRow] <- gettextf("Level %1$s: %2$s", level[hasRow], text[hasRow])
  }

  return(text[keep])
}

.robmaTermTests                          <- function(fit, options, selectedVariable) {
  termTests <- .robmaRowTermTests(fit, options)
  termTests <- termTests[termTests[["term"]] == .maVariableNames(selectedVariable, options[["predictors"]]), , drop = FALSE]
  return(termTests)
}

# Bubble plot ----

.robmaMakeBubblePlotDataset              <- function(fit, options) {

  # extract options
  separateLines        <- unlist(options[["bubblePlotSeparateLines"]])
  separatePlots        <- unlist(options[["bubblePlotSeparatePlots"]])
  selectedVariable     <- options[["bubblePlotSelectedVariable"]][[1]][["variable"]]
  selectedVariableType <- options[["predictors.types"]][options[["predictors"]] == selectedVariable]
  dataset              <- attr(fit, "dataset")
  sdFactor             <- options[["bubblePlotSdFactorCovariates"]]

  # values of the selected variable, the separating variables, and the remaining variables
  .robmaBubblePlotValues <- function(variable, trend = FALSE) {
    if (is.factor(dataset[[variable]]))
      return(factor(levels(dataset[[variable]]), levels = levels(dataset[[variable]])))
    if (trend) {
      xRange <- range(jaspGraphs::getPrettyAxisBreaks(range(dataset[[variable]])))
      return(seq(xRange[1], xRange[2], length.out = 101))
    }
    return(mean(dataset[[variable]]) + c(-1, 0, 1) * sdFactor * stats::sd(dataset[[variable]]))
  }

  separateVariables  <- unname(c(separateLines, separatePlots))
  remainingVariables <- setdiff(.robmaModeratorVariables(options), c(selectedVariable, separateVariables))
  selectedGrid       <- expand.grid(c(
    stats::setNames(list(.robmaBubblePlotValues(selectedVariable, trend = selectedVariableType == "scale")), selectedVariable),
    stats::setNames(lapply(separateVariables, .robmaBubblePlotValues), separateVariables)
  ))

  # remaining factors are averaged over their levels and remaining continuous variables are set to their means
  remainingGrid <- expand.grid(lapply(stats::setNames(remainingVariables, remainingVariables), function(variable) {
    if (is.factor(dataset[[variable]])) .robmaBubblePlotValues(variable) else mean(dataset[[variable]])
  }))
  if (nrow(remainingGrid) == 0)
    remainingGrid <- data.frame(row.names = 1)

  newData <- do.call(rbind, lapply(seq_len(nrow(remainingGrid)), function(i) {
    cbind(selectedGrid, remainingGrid[rep(i, nrow(selectedGrid)), , drop = FALSE])
  }))

  # posterior samples of the publication bias-adjusted effect size (draws x grid points)
  predictions <- stats::predict(fit, newdata = newData, type = "terms", bias_adjusted = TRUE, quiet = TRUE)
  predictions <- Reduce(`+`, lapply(seq_len(nrow(remainingGrid)), function(i) {
    predictions[, (i - 1) * nrow(selectedGrid) + seq_len(nrow(selectedGrid)), drop = FALSE]
  })) / nrow(remainingGrid)

  # compute the estimate and credible interval
  computedMarginalMeans <- data.frame(
    est = apply(predictions, 2, mean),
    lCi = apply(predictions, 2, stats::quantile, prob = .robmaProbs(options)[1]),
    uCi = apply(predictions, 2, stats::quantile, prob = .robmaProbs(options)[2]),
    lPi = NA,
    uPi = NA
  )

  ### modify and rename selectedGrid
  selectedGrid$selectedVariable <- selectedGrid[, selectedVariable]
  # deal with continuous variables dichotomization
  selectedGrid     <- .maDichotomizeVariablesLevels(selectedGrid, c(separateLines, separatePlots), options)
  continuousLevels <- attr(selectedGrid, "continuousLevels")
  # collapse factor levels if multiple selected
  selectedGrid <- .maMergeVariablesLevels(selectedGrid, separateLines, "separateLines")
  selectedGrid <- .maMergeVariablesLevels(selectedGrid, separatePlots, "separatePlots")
  # remove original names
  selectedGrid <- selectedGrid[, setdiff(names(selectedGrid), c(selectedVariable, separateLines, separatePlots)), drop = FALSE]

  ### merge and add attributes
  dfPlot <- cbind.data.frame(selectedGrid, computedMarginalMeans)

  attr(dfPlot, "selectedVariable")     <- selectedVariable
  attr(dfPlot, "selectedVariableType") <- selectedVariableType
  attr(dfPlot, "separateLines")        <- paste(separateLines, collapse = " | ")
  attr(dfPlot, "separatePlots")        <- paste(separatePlots, collapse = " | ")
  attr(dfPlot, "variablesLines")       <- separateLines
  attr(dfPlot, "variablesPlots")       <- separatePlots
  attr(dfPlot, "continuousLevels")     <- continuousLevels[!sapply(continuousLevels, is.null)]
  attr(dfPlot, "xRange")               <- if (selectedVariableType == "scale") range(selectedGrid[["selectedVariable"]])

  return(dfPlot)
}
