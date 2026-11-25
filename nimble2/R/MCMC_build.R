buildMCMC <- nimbleFunction(
  name = "MCMC",
  setup = function(conf, ...) {
    model <- conf$model
    my_initializeModel <- initializeModel(model)
    mvClass <- modelValues(model) # This differs from nimble.
    mvSaved <- mvClass$new()
    resize(mvSaved, 1)
    samplerFunctions <- nimbleFunctionList(sampler_BASE)

    ## TODO: nimble does monitor setup in MCMCconf. Doing it here for simplicity for now.
    monitors <- conf$monitors
    if (is.null(monitors)) {
      monitors <- model$getNodes(stochOnly = TRUE, includeData = FALSE, topOnly = TRUE)
      monitors <- sapply(monitors, \(x) x$varName)
    } else {
      monitors <- sapply(monitors, \(x) as.character(getVarAndIndices(x)$varName), USE.NAMES = FALSE)
    }

    mvSamplesClass <- modelValues(model, subset = monitors)
    mvSamples <- mvSamplesClass$new()
    resize(mvSamples, 1000) # placeholder as resize on mv not working in run code

    iterationTotal <- 0
    iterUntilSaveVec <- 0 |> setNimType(list(nDim = 1, type = "double"))
    samplerTimes <- 0 |> setNimType(list(nDim = 1, type = "double"))
    samplerExecutionOrder <- conf$samplerExecutionOrder
    m <- length(samplerExecutionOrder)

    thinToUseVec <- conf$thin |> setNimType(list(nDim = 1, type = "double"))
    firstRun <- TRUE

    newSamplerExecutionOrder <- as.list(samplerExecutionOrder)
    lens <- rep(0, length(conf$samplerConfs))
    cnt <- 1
    for (i in seq_along(conf$samplerConfs)) {
      # `buildSampler` will now return multiple samplers if given a nodeRange with multiple nodes.
      # This is a bit awkward in that we can't concatenate to the existing nfl.
      results <- conf$samplerConfs[[i]]$buildSampler(model = model, mvSaved = mvSaved)
      lens[i] <- length(results)
      for (j in 1:lens[i]) {
        samplerFunctions[[cnt + j - 1]] <- results[[j]]
      }
      if (lens[i] > 1) {
        # Push the indices out to reflect insertion of multiple samplers.
        newSamplerExecutionOrder <- lapply(
          seq_along(samplerExecutionOrder),
          \(idx) if (samplerExecutionOrder[idx] > i) {
            newSamplerExecutionOrder[[idx]] + lens[i] - 1
          } else {
            newSamplerExecutionOrder[[idx]]
          }
        )
        pos <- which(samplerExecutionOrder == i)
        newSamplerExecutionOrder[[pos]] <- newSamplerExecutionOrder[[pos]]:(newSamplerExecutionOrder[[pos]] + lens[i] - 1)
      }
      cnt <- cnt + lens[i]
    }
    samplerExecutionOrder <- unlist(newSamplerExecutionOrder) |> setNimType(list(nDim = 1, type = "double"))
    m <- length(samplerExecutionOrder)
    p <- length(samplerFunctions)
    if (p != length(samplerExecutionOrder)) {
      stop("`samplerExecutionOrder` length should equal number of samplers. Unexpected result in `buildMCMC`.")
    }
  },
  run = function(niter = integer()) { # ,
    # Default values not working.
    ## reset                 = TRUE, # logical(default = TRUE),
    ## resetMV               = FALSE, # logical(default = FALSE), ## Allows resetting mvSamples when reset==FALSE
    ## time                  = FALSE, # logical(default = FALSE),
    ## progressBar           = TRUE, # logical(default = TRUE),
    ## ## reinstate samplerExecutionOrder as a runtime argument, once we support non-scalar default values for runtime arguments:
    ## ##samplerExecutionOrder = integer(1, default = -1)
    ## nburnin               = 0, # double(default =  0),
    ## thin                  = 1, #  double(default = -1),
    ## thin2                 = 1, # double(default = -1),
    ## resetWAIC             = TRUE, #logical(default = TRUE),
    ## initializeModel       = TRUE, #logical(default = TRUE),
    ## chain                 = 1) { # integer(default =  1)) {

    reset <- TRUE
    resetMV <- FALSE
    time <- FALSE
    progressBar <- TRUE
    nburnin <- 0
    thin <- 1
    thin2 <- 1
    resetWAIC <- TRUE
    initializeModel <- TRUE
    chain <- 1
    if (niter < 0) nStop("cannot specify niter < 0")
    if (nburnin < 0) nStop("cannot specify nburnin < 0")
    if (nburnin > niter) nStop("cannot specify nburnin > niter")
    if (firstRun) reset <- TRUE ## compulsory reset on first run of MCMC
    firstRun <<- FALSE
    mvSamples_copyRow <- 0
    if (initializeModel) my_initializeModel$run()


    # mvSamples2_copyRow <- 0
    for (i in 1:p) { # length(samplerFunctions)) # seq_along(samplerFunctions))
      samplerFunctions[[i]]$reset()
    }
    setSize(samplerTimes, length(samplerFunctions))
    iterationTotal <<- 0
    iterUntilSaveVec <<- thinToUseVec

    nimCopy(from = model, to = mvSaved, row = 1, logProb = TRUE)
    # Not implemented?
    # resize(mvSamples, mvSamples_copyRow  + 1 + floor((niter-nburnin-iterUntilSaveVec[1]) / thinToUseVec[1]))
    # resize(mvSamples2, mvSamples2_copyRow + 1 + floor((niter-nburnin-iterUntilSaveVec[2]) / thinToUseVec[2]))
    if (niter < 1) {
      return(0)
    }
    progress_bar("Sampling", total = niter)
    for (iter in 1:niter) {
      iterationTotal <<- iterationTotal + 1
      checkInterrupt()
      ## TODO: will we have seq_along?
      for (i in 1:p) { # length(samplerExecutionOrder)) {
        ind <- samplerExecutionOrder[i]
        samplerFunctions[[ind]]$run()
      }
      if (iter > nburnin) {
        iterUntilSaveVec <<- iterUntilSaveVec - 1
        ## save samples
        iterPostBurnin <- iterationTotal - nburnin
        if (iterUntilSaveVec[1] == 0) {
          mvSamples_copyRow <- mvSamples_copyRow + 1
          nimCopy(from = model, to = mvSamples, row = mvSamples_copyRow, nodes = monitors)
          iterUntilSaveVec[1] <<- thinToUseVec[1]
        }
      }
      progress_update() # Slow when called many times (e.g. in fast MCMC with many iterations; see nCompiler issue #246.
    }
    ## after_chain methods
    for (i in 1:p) {
      samplerFunctions[[i]]$after_chain()
    }
    returnType(double()) # void not implemented?
    return(0)
  },
  methods = list(
    getTimes = function() {
      returnType(double(1))
      return(samplerTimes)
    }
  )
)
