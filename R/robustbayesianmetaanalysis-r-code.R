# Robust Bayesian meta-analysis R-code output.
#
# Displays the reproducible RoBMA call built by '.robmaFitArguments'.

.robmaShowRobmaRCode                     <- function(jaspResults, options) {

  if (!.maReady(options) || !is.null(jaspResults[["robmaRCode"]]))
    return()

  robmaRCode <- createJaspHtml(title = gettext("RoBMA R Code"))
  robmaRCode$dependOn(c(.robmaDependencies, "showRoBMARCode"))
  robmaRCode$position <- 99

  robmaRCode$text <- .maTransformToHtml(.robmaMakeRobmaCallText(options))

  jaspResults[["robmaRCode"]] <- robmaRCode

  return()
}

.robmaMakeRobmaCallText                  <- function(options) {

  arguments <- lapply(.robmaFitArguments(options), .robmaDeparseArgument)

  return(paste0(
    "library(RoBMA)\n\n",
    .maFormatRCall(.robmaFitFunction(options), arguments)
  ))
}

.robmaDeparseArgument                    <- function(x) {

  # the code uses the original (possibly non-syntactic) column names: column references are escaped strings
  # (RoBMA looks up character values in 'data'), formula variables and moderator prior names are backticked when needed
  if (is.name(x) && !identical(x, as.name("dataset")))
    return(deparse(jaspBase::decodeColNames(as.character(x))))

  if (inherits(x, "formula")) {
    termsObject <- stats::terms(x)
    termLabels  <- vapply(strsplit(attr(termsObject, "term.labels"), ":", fixed = TRUE), function(variables) paste(.robmaColumnRName(variables), collapse = ":"), character(1))
    return(paste0("~ ", paste(termLabels, collapse = " + "), if (attr(termsObject, "intercept") == 0) " - 1"))
  }

  # place each prior distribution of a list on a separate line (prior distributions of moderators are named by the column)
  if (is.call(x) && identical(x[[1]], as.name("list")) && (length(x) > 2 || !is.null(names(x)))) {
    elements <- vapply(as.list(x)[-1], .robmaDeparseArgument, character(1))
    if (!is.null(names(x)))
      elements <- paste(.robmaColumnRName(names(x)[-1]), "=", elements)
    return(paste0("list(\n\t\t", paste(elements, collapse = ",\n\t\t"), "\n\t)"))
  }

  return(paste(deparse(x, width.cutoff = 500), collapse = ""))
}

.robmaColumnRName                        <- function(encodedNames) {
  return(vapply(jaspBase::decodeColNames(encodedNames), function(name) deparse(as.name(name), backtick = TRUE), character(1), USE.NAMES = FALSE))
}
