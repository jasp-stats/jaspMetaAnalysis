# Forest plot model-summary data.
#
# Builds additional-section state, estimated marginal means, and model information.

.forestPlotCreateAdditionalSectionState <- function() {

  return(list(
    row         = 1,
    information = list(),
    objects     = list()
  ))
}

.forestPlotCreateAdditionalRow          <- function(label, row, est = NA, lCi = NA, uCi = NA, test = "", face = NA) {

  return(data.frame(
    "label" = label,
    "y"     = row,
    "est"   = est,
    "lCi"   = lCi,
    "uCi"   = uCi,
    "test"  = test,
    "face"  = face
  ))
}

.forestPlotAppendAdditionalRow         <- function(state, label, est = NA, lCi = NA, uCi = NA, test = "", face = NA) {

  row <- state[["row"]]
  state[["information"]][[row]] <- .forestPlotCreateAdditionalRow(
    label = label,
    row   = row,
    est   = est,
    lCi   = lCi,
    uCi   = uCi,
    test  = test,
    face  = face
  )
  state[["row"]] <- row + 1

  return(state)
}

.forestPlotAppendAdditionalDiamond     <- function(state, label, est, lCi, uCi, test = "", face = NA, mapColor = NA) {

  row <- state[["row"]]
  state[["information"]][[row]] <- .forestPlotCreateAdditionalRow(
    label = label,
    row   = row,
    est   = est,
    lCi   = lCi,
    uCi   = uCi,
    test  = test,
    face  = face
  )
  state[["objects"]][[row]] <- .maMakeDiamondDataFrame(
    est = est,
    lCi = lCi,
    uCi = uCi,
    row = row,
    id  = row
  )
  state[["objects"]][[row]]$mapColor <- mapColor
  state[["row"]] <- row + 1

  return(state)
}

.forestPlotAppendAdditionalInterval    <- function(state, label = NA, lCi = NA, uCi = NA, test = "", face = NA, drawRectangle = TRUE, mapColor = NA) {

  row <- state[["row"]]
  state[["information"]][[row]] <- .forestPlotCreateAdditionalRow(
    label = label,
    row   = row,
    est   = NA,
    lCi   = lCi,
    uCi   = uCi,
    test  = test,
    face  = face
  )

  if (drawRectangle) {
    state[["objects"]][[row]] <- .maMakeRectangleDataFrame(
      lCi = lCi,
      uCi = uCi,
      row = row,
      id  = row
    )
    state[["objects"]][[row]]$mapColor <- mapColor
  }

  state[["row"]] <- row + 1

  return(state)
}

.forestPlotAppendAdditionalSpacer      <- function(state) {

  state[["row"]] <- state[["row"]] + 1

  return(state)
}

.forestPlotResolveTestPlacement       <- function(showTest, options, allowBelow = TRUE) {

  # Forest-plot tests can be rendered inline with the label, in the right panel,
  # or on a separate row below when prediction intervals already occupy a second row.
  placeRight <- showTest && options[["forestPlotTestsInRightPanel"]]
  placeBelow <- showTest && allowBelow && !options[["forestPlotTestsInRightPanel"]] && options[["forestPlotPredictionIntervals"]]

  return(list(
    right = placeRight,
    below = placeBelow,
    left  = showTest && !placeRight && !placeBelow
  ))
}

.forestPlotApplyLeftTestLabel         <- function(label, testText, testPlacement) {
  return(if (isTRUE(testPlacement[["left"]])) paste0(label, ": ", testText) else label)
}

.forestPlotApplyRightTestLabel        <- function(testText, testPlacement) {
  return(if (isTRUE(testPlacement[["right"]])) testText else "")
}

.forestPlotAppendBelowTestRow         <- function(state, testText, testPlacement) {

  if (!isTRUE(testPlacement[["below"]])) {
    return(state)
  }

  return(.forestPlotAppendAdditionalRow(
    state = state,
    label = testText
  ))
}

.forestPlotAppendEstimateWithInterval <- function(state, label, estimate, testText, testPlacement,
                                                  showPredictionIntervals, drawRectangle = showPredictionIntervals,
                                                  face = NA, mapColor = NA) {

  # Additional sections reuse the same visual pattern: one estimate row plus an
  # optional second row for prediction intervals and/or below-label test text.
  state <- .forestPlotAppendAdditionalDiamond(
    state    = state,
    label    = .forestPlotApplyLeftTestLabel(label, testText, testPlacement),
    est      = estimate[["est"]],
    lCi      = estimate[["lCi"]],
    uCi      = estimate[["uCi"]],
    test     = .forestPlotApplyRightTestLabel(testText, testPlacement),
    face     = face,
    mapColor = mapColor
  )

  if (isTRUE(testPlacement[["below"]]) || showPredictionIntervals) {
    state <- .forestPlotAppendAdditionalInterval(
      state         = state,
      label         = if (isTRUE(testPlacement[["below"]])) testText else NA,
      lCi           = if (showPredictionIntervals) estimate[["lPi"]] else NA,
      uCi           = if (showPredictionIntervals) estimate[["uPi"]] else NA,
      drawRectangle = drawRectangle,
      mapColor      = mapColor
    )
  }

  return(state)
}

.forestPlotFinalizeAdditionalSectionState <- function(state) {

  return(list(
    information = .forestPlotBindDataFrames(state[["information"]]),
    objects     = .forestPlotBindDataFrames(state[["objects"]])
  ))
}

.forestPlotAdditionalSectionPreamble <- function(fit, options) {

  if (is.null(fit) || jaspBase::isTryError(fit)) {
    return(NULL)
  }

  if (.mammHasMultipleHeterogeneities(options)) {
    options[["predictionIntervals"]]           <- FALSE
    options[["forestPlotPredictionIntervals"]] <- FALSE
  }

  return(options)
}

.forestPlotBuildEstimatedMarginalMeans <- function(fit, options){

  options <- .forestPlotAdditionalSectionPreamble(fit, options)
  if (is.null(options)) {
    return(NULL)
  }

  if (!.maIsClassical(options)) {
    options[["forestPlotEstimatedMarginalMeansCoefficientTests"]] <- options[["forestPlotEstimatedMarginalMeansCoefficientTestsAgainst0"]]
    options[["predictionIntervals"]]           <- FALSE
    options[["forestPlotPredictionIntervals"]] <- FALSE

    # disable tests when no averaging is performed
    if (!(options[["bayesianModelAveragingModerations"]] || options[["bayesianModelAveragingEffectSize"]])) {
      options[["forestPlotEstimatedMarginalMeansTermTests"]]        <- FALSE
      options[["forestPlotEstimatedMarginalMeansCoefficientTests"]] <- FALSE
    }
  }


  state <- .forestPlotCreateAdditionalSectionState()

  classical                            <- .maIsClassical(options)
  fitWrapper                           <- list(fit = fit)
  estimatedMarginalMeansTestsStatistics <- options[["forestPlotAuxiliaryTestsInformation"]] == "statisticAndPValue"
  estimatedMarginalMeansVariables      <- unlist(options[["forestPlotEstimatedMarginalMeansSelectedVariables"]])
  termTestPlacement                    <- .forestPlotResolveTestPlacement(
    options[["forestPlotEstimatedMarginalMeansTermTests"]],
    options,
    allowBelow = FALSE
  )
  coefficientTestPlacement             <- .forestPlotResolveTestPlacement(
    options[["forestPlotEstimatedMarginalMeansCoefficientTests"]],
    options
  )

  # add marginal estimates
  for (variable in estimatedMarginalMeansVariables) {

    if (classical) {
      tempTermTest               <- .maTermTests(fit, options, variable)
      tempEstimatedMarginalMeans <- .maComputeMarginalMeansVariable(
        fit,
        options,
        variable,
        options[["forestPlotEstimatedMarginalMeansCoefficientTestsAgainst"]],
        "effectSize"
      )
      tempTestText               <- .maPrintTermTest(tempTermTest, estimatedMarginalMeansTestsStatistics)
    } else {
      tempTermTest               <- .robmaTermTests(fit, options, variable)
      tempEstimatedMarginalMeans <- .robmaComputeMarginalMeansVariable(
        fitWrapper,
        options,
        variable,
        conditional = options[["forestPlotConditionalEstimates"]]
      )
      tempTestText               <- .robmaPrintBfTest(tempTermTest, options)

      # marginal means that RoBMA cannot compute (e.g., conditional on a component without an alternative hypothesis)
      if (is.null(tempEstimatedMarginalMeans) || nrow(tempEstimatedMarginalMeans) == 0) {
        state <- .forestPlotAppendAdditionalRow(state = state, label = gettextf("%1$s: not available", variable))
        state <- .forestPlotAppendAdditionalSpacer(state)
        next
      }
    }


    # add term information
    state <- .forestPlotAppendAdditionalRow(
      state = state,
      label = .forestPlotApplyLeftTestLabel(variable, tempTestText, termTestPlacement),
      test  = .forestPlotApplyRightTestLabel(tempTestText, termTestPlacement)
    )

    # add levels information
    for (j in seq_len(nrow(tempEstimatedMarginalMeans))) {

      if (classical) {
        tempCoefficientTest <- .maPrintCoefficientTest(tempEstimatedMarginalMeans[j,], estimatedMarginalMeansTestsStatistics)
      } else {
        tempCoefficientTest <- .robmaPrintBfTest(tempEstimatedMarginalMeans[j,], options)
      }

      state <- .forestPlotAppendEstimateWithInterval(
        state                   = state,
        label                   = tempEstimatedMarginalMeans$value[j],
        estimate                = tempEstimatedMarginalMeans[j, ],
        testText                = tempCoefficientTest,
        testPlacement           = coefficientTestPlacement,
        showPredictionIntervals = options[["forestPlotPredictionIntervals"]],
        face                    = "italic",
        mapColor                = if (options[["forestPlotMappingColor"]] == variable) tempEstimatedMarginalMeans$value[j] else NA
      )
    }

    # add empty row
    state <- .forestPlotAppendAdditionalSpacer(state)
  }

  # add adjusted effect size estimate
  # (RoBMA marginal means fix factors with treatment contrasts at their reference level, the intercept is then not an adjusted estimate)
  if (options[["forestPlotEstimatedMarginalMeansAdjustedEffectSizeEstimate"]]) {

    adjustedEstimateLabel <- if (!classical && !.robmaIsMetaregressionCentered(options)) gettext("Intercept estimate") else gettext("Adjusted estimate")

    if (classical) {
      tempEstimatedMarginalMeans <- .maComputeMarginalMeansVariable(
        fit,
        options,
        "",
        options[["forestPlotEstimatedMarginalMeansCoefficientTestsAgainst"]],
        "effectSize"
      )
      tempCoefficientTest <- .maPrintCoefficientTest(tempEstimatedMarginalMeans, estimatedMarginalMeansTestsStatistics)
    } else {
      tempEstimatedMarginalMeans <- .robmaComputeMarginalMeansVariable(
        fitWrapper,
        options,
        "intercept",
        conditional = options[["forestPlotConditionalEstimates"]]
      )
      if (is.null(tempEstimatedMarginalMeans) || nrow(tempEstimatedMarginalMeans) == 0) {
        state <- .forestPlotAppendAdditionalRow(state = state, label = gettextf("%1$s: not available", adjustedEstimateLabel))
        return(.forestPlotFinalizeAdditionalSectionState(state))
      }
      tempCoefficientTest <- .robmaPrintBfTest(tempEstimatedMarginalMeans[1,], options)
    }

    state <- .forestPlotAppendEstimateWithInterval(
      state                   = state,
      label                   = adjustedEstimateLabel,
      estimate                = tempEstimatedMarginalMeans,
      testText                = tempCoefficientTest,
      testPlacement           = coefficientTestPlacement,
      showPredictionIntervals = options[["forestPlotPredictionIntervals"]]
    )
  }

  return(.forestPlotFinalizeAdditionalSectionState(state))
}

# Convert fitted-model summaries into normalized rows for the additional
# model-information section of the forest plot.
.forestPlotBuildModelInformation       <- function(fit, options){

  options <- .forestPlotAdditionalSectionPreamble(fit, options)
  if (is.null(options)) {
    return(NULL)
  }

  if (!any(unlist(options[c(
    "forestPlotEffectSizeUnadjustedFixedEffectEstimate",
    "forestPlotEffectSizeUnadjustedRandomEffectsEstimate",
    "forestPlotPublicationBiasTest",
    "forestPlotEffectSizeFixedEffectEstimate",
    "forestPlotEffectSizeFixedEffectTest",
    "forestPlotEffectSizePooledEstimate",
    "forestPlotEffectSizePooledEstimateTest",
    "forestPlotEffectSizeModerationTest",
    "forestPlotHeterogeneityTest",
    "forestPlotHeterogeneityTestWald",
    "forestPlotHeterogeneityTestLRT",
    "forestPlotHeterogeneityEstimateTau",
    "forestPlotHeterogeneityEstimateTau2",
    "forestPlotHeterogeneityEstimateI2",
    "forestPlotHeterogeneityEstimateH2",
    "forestPlotHeterogeneityModerationTest"
  )])))
    return(NULL)

  classical                   <- .maIsClassical(options)
  standardClassical           <- .maIsClassical(options, notMHP = TRUE)
  method                      <- .maGetMethodOptions(options)
  randomEffectsMethod         <- !method %in% c("FE", "EE", "MH", "PETO")
  # single heterogeneity estimates (tau, I2, ...) are not defined for multilevel/multivariate models
  heterogeneityEstimates      <- randomEffectsMethod && !.maIsMultilevelMultivariate(options)
  mantelHaenszelMethod        <- method %in% c("MH", "PETO")
  heterogeneityMetaregression <- .maIsMetaregressionHeterogeneity(options)
  scaleRegression             <- options[["analysis"]] == "metaAnalysis" && heterogeneityMetaregression
  testsStatistics             <- options[["forestPlotAuxiliaryTestsInformation"]] == "statisticAndPValue"

  state <- .forestPlotCreateAdditionalSectionState()

  if (isTRUE(options[["forestPlotHeterogeneityTest"]]) && ((classical && !.maIsGLMM(options)) || isTRUE(options[["bayesianModelAveragingHeterogeneity"]]))) {
    state <- .forestPlotAppendAdditionalRow(
      state = state,
      label = if (classical) .maPrintQTest(fit) else .robmaPrintTest(fit, options, "heterogeneity")
    )
  }

  if (isTRUE(options[["forestPlotHeterogeneityTestWald"]]) && .maIsGLMM(options)) {
    state <- .forestPlotAppendAdditionalRow(
      state = state,
      label = .maPrintQTest(fit, type = "Wald")
    )
  }

  if (isTRUE(options[["forestPlotHeterogeneityTestLRT"]]) && .maIsGLMM(options)) {
    state <- .forestPlotAppendAdditionalRow(
      state = state,
      label = .maPrintQTest(fit, type = "LRT")
    )
  }

  if (heterogeneityEstimates && options[["forestPlotHeterogeneityEstimateTau"]]) {
    state <- .forestPlotAppendAdditionalRow(
      state = state,
      label = if (classical) .maPrintHeterogeneityEstimate(fit, options, digits = options[["forestPlotAuxiliaryDigits"]], parameter = "tau")
        else .robmaPrintPooledEstimate(fit, options, digits = options[["forestPlotAuxiliaryDigits"]], parameter = "tau", conditional = options[["forestPlotConditionalEstimates"]])
    )
  }

  if (heterogeneityEstimates && options[["forestPlotHeterogeneityEstimateTau2"]]) {
    state <- .forestPlotAppendAdditionalRow(
      state = state,
      label = if (classical) .maPrintHeterogeneityEstimate(fit, options, digits = options[["forestPlotAuxiliaryDigits"]], parameter = "tau2")
        else .robmaPrintPooledEstimate(fit, options, digits = options[["forestPlotAuxiliaryDigits"]], parameter = "tau2", conditional = options[["forestPlotConditionalEstimates"]])
    )
  }

  if (heterogeneityEstimates && !heterogeneityMetaregression && options[["forestPlotHeterogeneityEstimateI2"]]) {
    state <- .forestPlotAppendAdditionalRow(
      state = state,
      label = if (classical) .maPrintHeterogeneityEstimate(fit, options, digits = options[["forestPlotAuxiliaryDigits"]], parameter = "I2")
        else .robmaPrintPooledEstimate(fit, options, digits = options[["forestPlotAuxiliaryDigits"]], parameter = "I2", conditional = options[["forestPlotConditionalEstimates"]])
    )
  }

  if (mantelHaenszelMethod && options[["forestPlotHeterogeneityEstimateI2"]]) {
    state <- .forestPlotAppendAdditionalRow(
      state = state,
      label = .mamhpPrintHeterogeneityEstimate(fit, options, digits = options[["forestPlotAuxiliaryDigits"]], parameter = "I2")
    )
  }

  if (heterogeneityEstimates && !heterogeneityMetaregression && options[["forestPlotHeterogeneityEstimateH2"]]) {
    state <- .forestPlotAppendAdditionalRow(
      state = state,
      label = if (classical) .maPrintHeterogeneityEstimate(fit, options, digits = options[["forestPlotAuxiliaryDigits"]], parameter = "H2")
        else .robmaPrintPooledEstimate(fit, options, digits = options[["forestPlotAuxiliaryDigits"]], parameter = "H2", conditional = options[["forestPlotConditionalEstimates"]])
    )
  }

  if (mantelHaenszelMethod && options[["forestPlotHeterogeneityEstimateH2"]]) {
    state <- .forestPlotAppendAdditionalRow(
      state = state,
      label = .mamhpPrintHeterogeneityEstimate(fit, options, digits = options[["forestPlotAuxiliaryDigits"]], parameter = "H2")
    )
  }

  if (.maIsMetaregressionEffectSize(options) && options[["forestPlotEffectSizeModerationTest"]]) {
    state <- .forestPlotAppendAdditionalRow(
      state = state,
      label = .maPrintModerationTest(fit, options, par = "effectSize")
    )
  }

  if (.maIsMetaregressionHeterogeneity(options) && options[["forestPlotHeterogeneityModerationTest"]]) {
    state <- .forestPlotAppendAdditionalRow(
      state = state,
      label = .maPrintModerationTest(fit, options, par = "heterogeneity")
    )
  }

  if (options[["forestPlotPublicationBiasTest"]] &&
      (!.maIsSelection(options) || .smHasPublicationBiasTest(fit)) &&
      (.maIsClassical(options) || (.robmaHasPublicationBias(options) && options[["bayesianModelAveragingPublicationBias"]]))) {
    state <- .forestPlotAppendAdditionalRow(
      state = state,
      label = if (.maIsSelection(options)) {
        .smPrintBiasTest(fit)
      } else if (.maIsPetPeese(options)) {
        .ppPrintBiasTest(fit, options)
      } else {
        gettextf("Publication bias: %1$s", .robmaPrintTest(fit, options, "bias", includeName = FALSE))
      }
    )
  }

  # unadjusted estimates for comparison with publication-bias adjusted models
  if (.maIsSelection(options) || .maIsPetPeese(options) || .maIsWaapWls(options)) {
    for (benchmark in c("fixedEffect", "randomEffects")) {
      state <- .forestPlotAppendUnadjustedEstimate(state, fit, options, benchmark, testsStatistics)
    }
  }

  if (
    standardClassical &&
    randomEffectsMethod &&
    !scaleRegression &&
    options[["forestPlotEffectSizeFixedEffectEstimate"]]
  ) {

    fixedEffectTestPlacement <- .forestPlotResolveTestPlacement(
      options[["forestPlotEffectSizeFixedEffectTest"]],
      options
    )

    tempPooledEstimate <- try(.maComputePooledEffectPlot(fit, options, forceFixed = TRUE))
    if (jaspBase::isTryError(tempPooledEstimate)) {
      stop(gettext("The fixed effect effect size could not be calculated."))
    }
    tempTestText       <- .maPrintCoefficientTest(tempPooledEstimate, testsStatistics)

    state <- .forestPlotAppendAdditionalDiamond(
      state = state,
      label = .forestPlotApplyLeftTestLabel(gettext("Fixed effect estimate"), tempTestText, fixedEffectTestPlacement),
      est   = tempPooledEstimate$est,
      lCi   = tempPooledEstimate$lCi,
      uCi   = tempPooledEstimate$uCi,
      test  = .forestPlotApplyRightTestLabel(tempTestText, fixedEffectTestPlacement)
    )
    state <- .forestPlotAppendBelowTestRow(state, tempTestText, fixedEffectTestPlacement)
  }

  if (classical && options[["forestPlotEffectSizePooledEstimate"]]) {

    pooledEffectTestPlacement <- .forestPlotResolveTestPlacement(
      options[["forestPlotEffectSizePooledEstimateTest"]],
      options
    )

    # a single diamond: models with multiple heterogeneity levels have one prediction interval per level
    multipleHeterogeneities <- .mammHasMultipleHeterogeneities(options, canAddOutput = TRUE)
    pooledOptions           <- options
    pooledOptions[["predictionIntervals"]] <- FALSE

    effectSizeName     <- gettext("Pooled effect")
    tempPooledEstimate <- try(.maComputePooledEffectPlot(fit, if (multipleHeterogeneities) pooledOptions else options))
    if (jaspBase::isTryError(tempPooledEstimate)) {
      stop(gettext("The pooled effect size could not be calculated."))
    }
    tempTestText       <- .maPrintCoefficientTest(tempPooledEstimate, testsStatistics)

    state <- .forestPlotAppendEstimateWithInterval(
      state                   = state,
      label                   = effectSizeName,
      estimate                = tempPooledEstimate,
      testText                = tempTestText,
      testPlacement           = pooledEffectTestPlacement,
      showPredictionIntervals = options[["forestPlotPredictionIntervals"]] && !multipleHeterogeneities
    )
  }

  if (!classical && options[["forestPlotEffectSizePooledEstimate"]]) {

    pooledEffectTestPlacement <- .forestPlotResolveTestPlacement(
      options[["bayesianModelAveragingEffectSize"]] && options[["forestPlotEffectSizePooledEstimateTest"]],
      options
    )

    effectSizeName         <- gettext("Pooled effect")
    tempPooledEstimate     <- try(.robmaComputePooledEffect(fit, options, conditional = options[["forestPlotConditionalEstimates"]]), silent = TRUE)
    tempTestText           <- .robmaPrintTest(fit, options, "effect", includeName = FALSE)
    isMetaregression       <- .maIsMetaregression(options)

    # estimates that RoBMA cannot compute (e.g., conditional on an effect component without an alternative hypothesis) are listed as not available
    if (jaspBase::isTryError(tempPooledEstimate)) {
      state <- .forestPlotAppendAdditionalRow(state = state, label = gettextf("%1$s: not available", effectSizeName))
    } else {
      # only in nonmeta-regression models the pooled effect size matches the overall test
      tempPooledEstimate$est <- tempPooledEstimate$mean
      state <- .forestPlotAppendEstimateWithInterval(
        state                   = state,
        label                   = effectSizeName,
        estimate                = tempPooledEstimate,
        testText                = if (isMetaregression) "" else tempTestText,
        testPlacement           = if (isMetaregression) list(right = FALSE, below = FALSE, left = FALSE) else pooledEffectTestPlacement,
        showPredictionIntervals = options[["forestPlotPredictionIntervals"]]
      )
    }

    if (isMetaregression && options[["forestPlotEffectSizePooledEstimateTest"]]) {

      # add the meta-regression intercept (the adjusted effect for centered contrasts) since it matches the meta-analytic test
      # (prediction intervals are available only for the pooled effect)
      effectSizeName   <- if (.robmaIsMetaregressionCentered(options)) gettext("Adjusted estimate") else gettext("Intercept estimate")
      tempTestEstimate <- try(.robmaComputeInterceptEffect(fit, options, conditional = options[["forestPlotConditionalEstimates"]]), silent = TRUE)

      if (jaspBase::isTryError(tempTestEstimate)) {
        state <- .forestPlotAppendAdditionalRow(state = state, label = gettextf("%1$s: not available", effectSizeName))
      } else {
        tempTestEstimate$est <- tempTestEstimate$mean
        state <- .forestPlotAppendEstimateWithInterval(
          state                   = state,
          label                   = effectSizeName,
          estimate                = tempTestEstimate,
          testText                = tempTestText,
          testPlacement           = pooledEffectTestPlacement,
          showPredictionIntervals = FALSE
        )
      }
    }
  }


  return(.forestPlotFinalizeAdditionalSectionState(state))
}

.forestPlotAppendUnadjustedEstimate    <- function(state, fit, options, benchmark, testsStatistics) {

  estimateOption <- switch(
    benchmark,
    fixedEffect   = "forestPlotEffectSizeUnadjustedFixedEffectEstimate",
    randomEffects = "forestPlotEffectSizeUnadjustedRandomEffectsEstimate"
  )

  if (!options[[estimateOption]])
    return(state)

  label <- switch(
    benchmark,
    fixedEffect   = gettext("Unadjusted fixed effect"),
    randomEffects = gettext("Unadjusted random effects")
  )
  testPlacement <- .forestPlotResolveTestPlacement(
    options[[paste0(sub("Estimate$", "", estimateOption), "Test")]],
    options
  )

  # the same scope and moderators as the adjusted model, without the bias adjustment
  # (a single estimate, also for models with multiple heterogeneity levels)
  options[["predictionIntervals"]] <- FALSE
  unadjustedFit      <- attr(fit, "unadjustedFits")[[benchmark]]
  tempPooledEstimate <- if (is.null(unadjustedFit) || jaspBase::isTryError(unadjustedFit)) unadjustedFit else try(.maComputePooledEffectPlot(unadjustedFit, options))
  if (is.null(tempPooledEstimate) || jaspBase::isTryError(tempPooledEstimate))
    stop(switch(
      benchmark,
      fixedEffect   = gettext("The unadjusted fixed effect estimate could not be calculated."),
      randomEffects = gettext("The unadjusted random effects estimate could not be calculated.")
    ))

  tempTestText <- .maPrintCoefficientTest(tempPooledEstimate, testsStatistics)

  state <- .forestPlotAppendAdditionalDiamond(
    state = state,
    label = .forestPlotApplyLeftTestLabel(label, tempTestText, testPlacement),
    est   = tempPooledEstimate$est,
    lCi   = tempPooledEstimate$lCi,
    uCi   = tempPooledEstimate$uCi,
    test  = .forestPlotApplyRightTestLabel(tempTestText, testPlacement)
  )
  state <- .forestPlotAppendBelowTestRow(state, tempTestText, testPlacement)

  return(state)
}
