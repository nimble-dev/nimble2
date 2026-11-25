extractControlElement <- function(controlList, elementName, defaultValue, error) {
  if (missing(controlList) | !is.list(controlList)) {
    stop("extractControlElement: controlList argument must be a list")
  }
  if (missing(elementName) | !is.character(elementName)) {
    stop("extractControlElement: elementName argument must be a character string variable name")
  }
  if (missing(defaultValue) & missing(error)) {
    stop("extractControlElement: must provide either defaultValue or error argument")
  }
  if (elementName %in% names(controlList)) {
    return(controlList[[elementName]])
  } else {
    if (!missing(defaultValue)) {
      return(defaultValue)
    } else {
      stop(error)
    }
  }
}


toNone <- function(x) {
  if (is.null(x) || (is.list(x) && !length(x))) x <- character()
  return(x)
}

# nFunction or nimbleFunction? Permanent C++?
decide <- nFunction(
  function(logMetropolisRatio = "numericScalar") {
    if (is_na(logMetropolisRatio)) {
      return(FALSE)
    }
    if (logMetropolisRatio > 0) {
      return(TRUE)
    }
    x <- runif(1, 0, 1) # Directly referencing as runif(1,0,1)[1] gives C++ compilation error that "nNumeric was not declared in this scope"
    if (x[1] < exp(logMetropolisRatio)) {
      return(TRUE)
    }
    return(FALSE)
  },
  returnType = "logicalScalar"
)

mcmc_determineCalcAndCopyNodes <- function(model, target) {
  targetNodes <- model$getNodes(target)
  predictiveNodes <- model$getNodes(predictiveOnly = TRUE)
  targetAllPP <- !length(setdiff_nodes(targetNodes, predictiveNodes))
  targetAnyPP <- length(intersect_nodes(targetNodes, predictiveNodes))
  if (targetAnyPP && !targetAllPP && !getNimbleOption("MCMCusePredictiveDependenciesInCalculations")) {
    stop("cannot assign samplers jointly to posterior predictive (PP) nodes and non-PP nodes, when MCMCusePredictiveDependenciesInCalculations option is FALSE", call. = FALSE)
  }
  if (targetAllPP) {
    calcNodes <- model$getDependencies(target, includePredictive = TRUE)
    calcNodesNoSelf <- model$getDependencies(target,
      self = FALSE,
      includePredictive = TRUE
    )
    copyNodes <- model$getDependencies(target, self = FALSE)
  } else {
    calcNodes <- model$getDependencies(target)
    calcNodesNoSelf <- model$getDependencies(target, self = FALSE)
    copyNodes <- calcNodesNoSelf
  }
  if (!is.null(copyNodes)) {
    isStochCopyNodes <- model$isStoch(copyNodes)
    copyNodesDeterm <- copyNodes[!isStochCopyNodes]
    copyNodesStoch <- copyNodes[isStochCopyNodes]
  } else {
    copyNodesDeterm <- copyNodesStoch <- NULL
  }
  ccList <- list(
    calcNodes = toNone(calcNodes), calcNodesNoSelf = toNone(calcNodesNoSelf),
    copyNodesDeterm = toNone(copyNodesDeterm), copyNodesStoch = toNone(copyNodesStoch)
  )
  return(ccList)
}


checkLogProb <- nFunction(
  function(logProb = "numericScalar", targetName = "characterScalar") { # , value = 'numericScalar') {
    if (is_na(logProb)) {
      return(-Inf)
    }
    if (logProb == Inf) {
      nMessage("MCMC sampling of `", targetName, "` encountered a log probability density of infinity. Results of sampling may not be valid.\n",
        level = WARN
      )
      # Rbrowser(view=c('logProb','value'))
    }
    return(logProb)
  },
  returnType = "numericScalar"
)


createNamesString <- function(target) {
  if (length(target) == 1) {
    return(target)
  }
  if (length(target) > 4) {
    target <- c(target[1:4], "...")
  }
  return(paste0("{", paste(target, collapse = ", "), "}"))
}

## Convert to nClass.
calcAdaptationFactor <- nimbleFunction(
  name = "calcAdaptationFactor",
  setup = function(paramDimension, adaptFactorExponent) {
    ## optimal acceptance rates:  (dim=1) .44,    (dim=2) .35,    (dim=3) .32,    (dim=4) .25,    (dim>=5) .234
    acceptanceRates <- c(0.44, 0.35, 0.32, 0.25, 0.234)
    if (paramDimension > 5) paramDimension <- 5
    optimalAR <- acceptanceRates[paramDimension]
    timesAdapted <- 0
    gamma1 <- 0
  },
  run = function(acceptanceRate = "numericScalar") {
    timesAdapted <<- timesAdapted + 1
    gamma1 <<- 1 / ((timesAdapted + 3)^adaptFactorExponent) ## need this variable separate; it's extracted for use in 'RW_block' sampler
    gamma2 <- 10 * gamma1
    adaptFactor <- exp(gamma2 * (acceptanceRate - optimalAR))
    returnType(double())
    return(adaptFactor)
  },
  methods = list(
    getGamma1 = function() {
      returnType(double())
      return(gamma1)
    },
    reset = function() {
      timesAdapted <<- 0
      gamma1 <<- 0
    }
  )
)

mcmc_processMonitorNames <- function(model, nodes) {
  isLogProbName <- grepl("^logProb_", nodes)
  expandedNodeNames <- model$expandNodeNames(nodes[!isLogProbName])
  origLogProbNames <- nodes[isLogProbName]
  expandedLogProbNames <- character()
  if (length(origLogProbNames) > 0) {
    nodeName_fromLogProbName <- gsub("^logProb_", "", origLogProbNames)
    expandedLogProbNames <- model$modelDef$nodeName2LogProbName(nodeName_fromLogProbName)
  }
  return(c(expandedNodeNames, expandedLogProbNames))
}
