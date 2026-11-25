sampler_BASE <- nimbleFunctionVirtual(
  name = "sampler_BASE",
  methods = list(
    reset        = function() {},
    before_chain = function(MCMCniter = "numericScalar", MCMCnburnin = "numericScalar", MCMCchain = "numericScalar") {},
    after_chain  = function() {}
  ),
  methodControl = list(
    before_chain = list(required = FALSE),
    after_chain  = list(required = FALSE)
  )
)

sampler_RW <- nimbleFunction(
  contains = sampler_BASE,
  name = "sampler_RW",
  setup = function(model, mvSaved, target, control = list()) {
    ## control list extraction
    logScale <- extractControlElement(control, "log", FALSE)
    reflective <- extractControlElement(control, "reflective", FALSE)
    adaptive <- extractControlElement(control, "adaptive", TRUE)
    adaptInterval <- extractControlElement(control, "adaptInterval", 200)
    adaptFactorExponent <- extractControlElement(control, "adaptFactorExponent", 0.8)
    scale <- extractControlElement(control, "scale", 1)
    ## node list generation
    target <- model$getNodes(target)
    targetName <- model$getNodes(target, returnScalarComponents = TRUE, nodesAsChars = TRUE)
    ccList <- mcmc_determineCalcAndCopyNodes(model, target)
    calcNodesNoSelf <- ccList$calcNodesNoSelf
    copyNodesDeterm <- ccList$copyNodesDeterm
    copyNodesStoch <- ccList$copyNodesStoch # not used: calcNodes
    ## numeric value generation
    scaleOriginal <- scale
    timesRan <- 0
    timesAccepted <- 0
    timesAdapted <- 0
    scaleHistory <- 0 |> setNimType(list(nDim = 1, type = "double"))
    acceptanceHistory <- 0 |> setNimType(list(nDim = 1, type = "double"))
    saveMCMChistory <- TRUE #  getNimbleOption('MCMCsaveHistory')
    optimalAR <- 0.44
    gamma1 <- 0
    ## checks
    if (length(targetName) > 1) stop("cannot use RW sampler on more than one target; try RW_block sampler")
    if (model$isDiscrete(target)) stop("cannot use RW sampler on discrete-valued target; try slice sampler")
    if (logScale & reflective) stop("cannot use reflective RW sampler on a log scale (i.e. with options log=TRUE and reflective=TRUE")
    if (adaptFactorExponent < 0) stop("cannot use RW sampler with adaptFactorExponent control parameter less than 0")
    if (scale < 0) stop("cannot use RW sampler with scale control parameter less than 0")
  },
  run = function() { # i = 'integerScalar') {
    # if(i==1) {  # Placeholder while running manually.
    model$calculate()
    #          nimCopy(from = model, to = mvSaved, row = 1, nodes = target, logProb = TRUE)
    #          nimCopy(from = model, to = mvSaved, row = 1, nodes = copyNodesDeterm, logProb = FALSE)
    #          nimCopy(from = model, to = mvSaved, row = 1, nodes = copyNodesStoch, logProbOnly = TRUE)
    # }
    currentValue <- model[[targetName]] # A bit awkward that need to distinguish targetName and target.
    propLogScale <- 0
    if (logScale) {
      propLogScale <- rnorm(1, mean = 0, sd = scale)
      propValue <- currentValue * exp(propLogScale)
    } else {
      propValue <- rnorm(1, mean = currentValue, sd = scale)
    }
    if (reflective) {
      lower <- model$getBound(target, "lower")
      upper <- model$getBound(target, "upper")
      while (propValue < lower | propValue > upper) {
        print("in reflective")
        if (propValue < lower) propValue <- 2 * lower - propValue
        if (propValue > upper) propValue <- 2 * upper - propValue
      }
    }
    model[[targetName]] <<- propValue
    # Should Rbrowser call be here or in checkLogProb when something weird happens. Better for modularity to do the former, but not clear that user will have sufficient access to useful variables for debugging in that case.
    logMHR <- checkLogProb(model$calculateDiff(target), targetName)
    if (logMHR == -Inf) {
      jump <- FALSE
      nimCopy(from = mvSaved, to = model, row = 1, nodes = target, logProb = TRUE)
    } else {
      logMHR <- logMHR + checkLogProb(model$calculateDiff(calcNodesNoSelf), targetName) + propLogScale
      jump <- decide(logMHR)
      if (jump) {
        nimCopy(from = model, to = mvSaved, row = 1, nodes = target, logProb = TRUE)
        nimCopy(from = model, to = mvSaved, row = 1, nodes = copyNodesDeterm, logProb = FALSE)
        nimCopy(from = model, to = mvSaved, row = 1, nodes = copyNodesStoch, logProbOnly = TRUE)
      } else {
        nimCopy(from = mvSaved, to = model, row = 1, nodes = target, logProb = TRUE)
        nimCopy(from = mvSaved, to = model, row = 1, nodes = copyNodesDeterm, logProb = FALSE)
        nimCopy(from = mvSaved, to = model, row = 1, nodes = copyNodesStoch, logProbOnly = TRUE)
      }
    }
    # Placeholder while running manually.
    #        nimCopy(from = model, to = mvSamples, row = i, nodes = target, logProb = TRUE)
    #        nimCopy(from = model, to = mvSamples, row = i, nodes = copyNodesDeterm, logProb = FALSE)
    #        nimCopy(from = model, to = mvSamples, row = i, nodes = copyNodesStoch, logProbOnly = TRUE)
    if (adaptive) adaptiveProcedure(jump)
  },
  methods = list(
    adaptiveProcedure = function(jump = logical()) {
      timesRan <<- timesRan + 1
      if (jump) timesAccepted <<- timesAccepted + 1
      if (timesRan %% adaptInterval == 0) {
        acceptanceRate <- timesAccepted / timesRan
        timesAdapted <<- timesAdapted + 1
        if (saveMCMChistory) {
          setSize(scaleHistory, timesAdapted) ## scaleHistory
          scaleHistory[timesAdapted] <<- scale ## scaleHistory
          setSize(acceptanceHistory, timesAdapted) ## scaleHistory
          acceptanceHistory[timesAdapted] <<- acceptanceRate ## scaleHistory
        }
        gamma1 <<- 1 / ((timesAdapted + 3)^adaptFactorExponent)
        gamma2 <- 10 * gamma1
        adaptFactor <- exp(gamma2 * (acceptanceRate - optimalAR))
        scale <<- scale * adaptFactor
        ## If there are upper and lower bounds, enforce a maximum scale of
        ## 0.5 * (upper-lower).  This is arbitrary but reasonable.
        ## Otherwise, for a poorly-informed posterior,
        ## the scale could grow without bound to try to reduce
        ## acceptance probability.  This creates enormous cost of
        ## reflections.
        if (reflective) {
          lower <- model$getBound(target, "lower")
          upper <- model$getBound(target, "upper")
          if (scale >= 0.5 * (upper - lower)) {
            scale <<- 0.5 * (upper - lower)
          }
        }
        timesRan <<- 0
        timesAccepted <<- 0
      }
    },
    setScale = function(newScale = "numericScalar") {
      scale <<- newScale
      scaleOriginal <<- newScale
    },
    getScaleHistory = function() { ## scaleHistory
      returnType(double(1))
      if (saveMCMChistory) {
        return(scaleHistory)
      } else {
        print("Please set 'nimbleOptions(MCMCsaveHistory = TRUE)' before building the MCMC.")
        return(nimNumeric(1, 0))
      }
    },
    getAcceptanceHistory = function() { ## scaleHistory
      returnType(double(1))
      if (saveMCMChistory) {
        return(acceptanceHistory)
      } else {
        print("Please set 'nimbleOptions(MCMCsaveHistory = TRUE)' before building the MCMC.")
        return(nimNumeric(1, 0))
      }
    },
    reset = function() {
      scale <<- scaleOriginal
      timesRan <<- 0
      timesAccepted <<- 0
      timesAdapted <<- 0
      if (saveMCMChistory) {
        scaleHistory <<- nimNumeric(1)
        acceptanceHistory <<- nimNumeric(1)
      }
      gamma1 <<- 0
    }
  )
)

sampler_RW_block <- nimbleFunction(
  name = "sampler_RW_block",
  setup = function(model, mvSaved, target, mvSamples, control = list()) {
    ## control list extraction
    adaptive <- extractControlElement(control, "adaptive", TRUE)
    adaptScaleOnly <- extractControlElement(control, "adaptScaleOnly", FALSE)
    adaptInterval <- extractControlElement(control, "adaptInterval", 200)
    adaptFactorExponent <- extractControlElement(control, "adaptFactorExponent", 0.8)
    scale <- extractControlElement(control, "scale", 1)
    propCov <- extractControlElement(control, "propCov", "identity")
    tries <- extractControlElement(control, "tries", 1)
    maxDimCovHistory <- extractControlElement(control, "maxDimCovHistory", 10)
    ## node list generation
    target <- model$getNodes(target)

    targetAsScalar <- model$expandNodeNames(target, returnScalarComponents = TRUE)
    ccList <- mcmc_determineCalcAndCopyNodes(model, target)
    calcNodes <- ccList$calcNodes
    copyNodesDeterm <- ccList$copyNodesDeterm
    copyNodesStoch <- ccList$copyNodesStoch # not used: calcNodesNoSelf
    calcNodesProposalStage <- target
    calcNodesDepStage <- toNone(setdiff_nodes(calcNodes, target))
    ## numeric value generation
    scaleOriginal <- scale
    timesRan <- 0
    timesAccepted <- 0
    timesAdapted <- 0
    d <- length(targetAsScalar)
    scaleHistory <- 0 |> setNimType(list(nDim = 1, type = "double"))
    acceptanceHistory <- 0 |> setNimType(list(nDim = 1, type = "double"))

    propCovHistory <- if (d <= maxDimCovHistory) array(0, c(2, d, d)) else array(0, c(2, 2, 2)) ## scaleHistory
    saveMCMChistory <- isTRUE(getNimbleOption("MCMCsaveHistory"))
    if (is.character(propCov) && propCov == "identity") propCov <- diag(d)
    propCovOriginal <- propCov
    chol_propCov <- chol(propCov)
    chol_propCov_scale <- scale * chol_propCov
    empirSamp <- matrix(0, nrow = adaptInterval, ncol = d)
    ## nested function and function list definitions
    my_calcAdaptationFactor <- calcAdaptationFactor(d, adaptFactorExponent)
    ## checks
    if (any(model$isDiscrete(target))) warning("cannot use RW_block sampler on discrete-valued target") # This will become an error once we fix the designation of distributions in nimbleSCR to not be discrete.
    if (!inherits(propCov, "matrix")) stop("propCov must be a matrix\n")
    if (storage.mode(propCov) != "double") stop("propCov matrix must be numeric\n")
    if (!all(dim(propCov) == d)) stop("propCov matrix must have dimension ", d, "x", d, "\n")
    if (!isSymmetric(propCov)) stop("propCov matrix must be symmetric")
    if (adaptInterval < 2) stop("sampler_RW_block: `adaptInterval` must be at least 2")
    targetNamesPrint <- createNamesString(model$getNodes(target, nodesAsChars = TRUE))
  },
  run = function(j = "integerScalar") {
    if (j == 1) { # Placeholder while running manually.
      model$calculate()
      nimCopy(from = model, to = mvSaved, row = 1, nodes = target, logProb = TRUE)
      nimCopy(from = model, to = mvSaved, row = 1, nodes = copyNodesDeterm, logProb = FALSE)
      nimCopy(from = model, to = mvSaved, row = 1, nodes = copyNodesStoch, logProbOnly = TRUE)
    }

    for (i in 1:tries) {
      propValueVector <- generateProposalVector()
      values(model, target) <<- propValueVector
      lpD <- checkLogProb(model$calculateDiff(calcNodesProposalStage), targetNamesPrint)
      if (lpD == -Inf) {
        jump <- FALSE
        nimCopy(from = mvSaved, to = model, row = 1, nodes = calcNodesProposalStage, logProb = TRUE)
      } else {
        lpD <- lpD + checkLogProb(model$calculateDiff(calcNodesDepStage), targetNamesPrint)
        jump <- decide(lpD)
        if (jump) {
          nimCopy(from = model, to = mvSaved, row = 1, nodes = calcNodesProposalStage, logProb = TRUE)
          nimCopy(from = model, to = mvSaved, row = 1, nodes = copyNodesDeterm, logProb = FALSE)
          nimCopy(from = model, to = mvSaved, row = 1, nodes = copyNodesStoch, logProbOnly = TRUE)
        } else {
          nimCopy(from = mvSaved, to = model, row = 1, nodes = calcNodesProposalStage, logProb = TRUE)
          nimCopy(from = mvSaved, to = model, row = 1, nodes = copyNodesDeterm, logProb = FALSE)
          nimCopy(from = mvSaved, to = model, row = 1, nodes = copyNodesStoch, logProbOnly = TRUE)
        }
      }

      if (adaptive) adaptiveProcedure(jump)
    }
    # Placeholder while running manually.
    nimCopy(from = model, to = mvSamples, row = j, nodes = calcNodesProposalStage, logProb = TRUE)
    nimCopy(from = model, to = mvSamples, row = j, nodes = copyNodesDeterm, logProb = FALSE)
    nimCopy(from = model, to = mvSamples, row = j, nodes = copyNodesStoch, logProbOnly = TRUE)
  },
  methods = list(
    generateProposalVector = function() {
      propValueVector <- rmnorm_chol(1, values(model, target), chol_propCov_scale, 0) ## last argument specifies prec_param = FALSE
      returnType(double(1))
      return(propValueVector)
    },
    adaptiveProcedure = function(jump = logical()) {
      timesRan <<- timesRan + 1
      if (jump) timesAccepted <<- timesAccepted + 1
      if (!adaptScaleOnly) empirSamp[timesRan, 1:d] <<- values(model, target)
      if (timesRan %% adaptInterval == 0) {
        acceptanceRate <- timesAccepted / timesRan
        timesAdapted <<- timesAdapted + 1
        if (saveMCMChistory) {
          setSize(scaleHistory, timesAdapted) ## scaleHistory
          scaleHistory[timesAdapted] <<- scale ## scaleHistory
          setSize(acceptanceHistory, timesAdapted) ## scaleHistory
          acceptanceHistory[timesAdapted] <<- acceptanceRate ## scaleHistory
          if (d <= maxDimCovHistory) {
            propCovTemp <- propCovHistory ## scaleHistory
            setSize(propCovHistory, timesAdapted, d, d) ## scaleHistory
            if (timesAdapted > 1) { ## scaleHistory
              for (iTA in 1:(timesAdapted - 1)) { ## scaleHistory
                propCovHistory[iTA, 1:d, 1:d] <<- propCovTemp[iTA, 1:d, 1:d]
              }
            } ## scaleHistory
            propCovHistory[timesAdapted, 1:d, 1:d] <<- propCov[1:d, 1:d] ## scaleHistory
          }
        }
        adaptFactor <- my_calcAdaptationFactor$run(acceptanceRate)
        scale <<- scale * adaptFactor
        ## calculate empirical covariance, and adapt proposal covariance
        if (!adaptScaleOnly) {
          gamma1 <- my_calcAdaptationFactor$getGamma1()
          for (i in 1:d) empirSamp[, i] <<- empirSamp[, i] - mean(empirSamp[, i])
          empirCov <- (t(empirSamp) %*% empirSamp) / (timesRan - 1)
          propCov <<- propCov + gamma1 * (empirCov - propCov)
          chol_propCov <<- chol(propCov)
        }
        chol_propCov_scale <<- chol_propCov * scale
        timesRan <<- 0
        timesAccepted <<- 0
      }
    },
    setScale = function(newScale = double()) {
      scale <<- newScale
      scaleOriginal <<- newScale
      chol_propCov_scale <<- chol_propCov * scale
    },
    setPropCov = function(newPropCov = double(2)) {
      propCov <<- newPropCov
      propCovOriginal <<- newPropCov
      chol_propCov <<- chol(propCov)
      chol_propCov_scale <<- chol_propCov * scale
    },
    getScaleHistory = function() { ## scaleHistory
      if (!saveMCMChistory) print("Please set 'nimbleOptions(MCMCsaveHistory = TRUE)' before building the MCMC.")
      returnType(double(1))
      return(scaleHistory)
    },
    getAcceptanceHistory = function() { ## scaleHistory
      returnType(double(1))
      if (!saveMCMChistory) print("Please set 'nimbleOptions(MCMCsaveHistory = TRUE)' before building the MCMC.")
      return(acceptanceHistory)
    },
    getPropCovHistory = function() { ## scaleHistory
      if (!saveMCMChistory | d > maxDimCovHistory) print("Please set 'nimbleOptions(MCMCsaveHistory = TRUE)' before building the MCMC.  Note that to reduce memory use, proposal covariance histories are only saved for parameter vectors of length <= 10; this value can be modified using the 'maxDimCovHistory' control list element.")
      returnType(double(3))
      return(propCovHistory)
    },
    reset = function() {
      scale <<- scaleOriginal
      propCov <<- propCovOriginal
      chol_propCov <<- chol(propCov)
      chol_propCov_scale <<- chol_propCov * scale
      timesRan <<- 0
      timesAccepted <<- 0
      timesAdapted <<- 0
      if (saveMCMChistory) {
        scaleHistory <<- 0 # Ok to set to a scalar?
        acceptanceHistory <<- 0
        if (d <= maxDimCovHistory) {
          propCovHistory <<- nArray(0, dim = c(2, d, d))
        }
      }
      my_calcAdaptationFactor$reset()
    }
  )
)
