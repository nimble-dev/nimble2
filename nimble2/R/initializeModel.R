initializeModel <- nimbleFunction(
  name = "initializeModel",
  setup = function(model, silent = FALSE) {
    RHSonlyVars <- model$getNodes(includeRHSonly = TRUE, RHSonlyOnly = TRUE)
    # TODO: should we be importing all nimbleModel functions?
    RHSonlyVarsNames <- unlist(lapply(RHSonlyVars, \(x) x$toVarChars()))

    determNodes <- model$getNodes(determOnly = TRUE)
    determNodesNames <- unlist(lapply(determNodes, \(x) x$toNodeChars()))

    dataNodes <- model$getNodes(dataOnly = TRUE)
    dataNodesNames <- unlist(lapply(dataNodes, \(x) x$toNodeChars()))

    stochNodes <- model$getNodes(stochOnly = TRUE, includeData = FALSE)
    stochNodesNames <- unlist(lapply(stochNodes, \(x) x$toNodeChars()))

    nRHS <- length(RHSonlyVarsNames)
    nDeterm <- length(determNodesNames)
    nData <- length(dataNodesNames)
    nStoch <- length(stochNodesNames)

    # These need to be vectors for compilation and `|> setNimType(list(nDim = 1, type = "character"))` not working.
    if (length(RHSonlyVarsNames) == 1) {
      RHSonlyVarsNames <- c(RHSonlyVarsNames, "a")
    }
    if (length(determNodesNames) == 1) {
      determNodesNames <- c(determNodesNames, "a")
    }
    if (length(dataNodesNames) == 1) {
      dataNodesNames <- c(dataNodesNames, "a")
    }
    if (length(stochNodesNames) == 1) {
      stochNodesNames <- c(stochNodesNames, "a")
    }

    # NULL node cases would prevent compilation.
    dummyNode <- c(determNodes[[1]], dataNodes[[1]], stochNodes[[1]])
    dummyNames <- rep("a", 2) #  "a" |> setNimType(list(nDim = 1, type = "character"))
    if (nRHS == 0) {
      RHSonlyVars <- dummyNode[1]
      RHSonlyVarsNames <- dummyNames
    }
    if (nDeterm == 0) {
      determNodes <- dummyNode[1]
      determNodesNames <- dummyNames
    }
    if (nData == 0) {
      dataNodes <- dummyNode[1]
      dataNodesNames <- dummyNames
    }
    if (nStoch == 0) {
      stochNodes <- dummyNode[1]
      stochNodesNames <- dummyNames
    }
  },
  run = function() {
    if (nRHS > 0) {
      for (i in 1:nRHS) {
        check_rhs(i)
      }
    }
    if (nDeterm > 0) {
      for (i in 1:nDeterm) {
        initialize_determ(i)
      }
    }
    if (nData > 0) {
      for (i in 1:nData) {
        initialize_data(i)
      }
    }
    if (nStoch > 0) {
      for (i in 1:nStoch) {
        initialize_stoch_nondata(i)
      }
    }
  },
  methods = list(
    check_rhs = function(i = "integerScalar") {
      if (any_na(values(model, RHSonlyVars[i], mode = "raw"))) {
        nMessage("Right-hand-side only variable `", RHSonlyVarsNames[i], "` has a value of NA or NaN.", level = WARN)
      }
    },
    initialize_determ = function(i = "integerScalar") {
      model$calculate(determNodes[i])
      if (any_na(values(model, determNodes[i], mode = "node"))) {
        nMessage("Deterministic node `", determNodesNames[i], "` has a value of NA or NaN even after running `calculate`.", level = WARN)
      }
    },
    initialize_data = function(i = "integerScalar") {
      if (any_na(values(model, dataNodes[i], mode = "node"))) {
        nMessage("Data node `", dataNodesNames[i], "` has a value of NA or NaN.", level = WARN)
      }
      lp <- model$calculate(dataNodes[i])
      if (is_na(lp)) {
        nMessage("Data node `", dataNodesNames[i], "` has a logProb of NA or NaN.", level = WARN)
      } else {
        if (lp < -1e12) {
          nMessage("Data node `", dataNodesNames[i], "` logProb is ", lp, ".", level = WARN)
        }
      }
    },
    initialize_stoch_nondata = function(i = "integerScalar") {
      if (any_na(values(model, stochNodes[i], mode = "node"))) {
        model$simulate(stochNodes[i])
        if (any_na(values(model, stochNodes[i], mode = "node"))) {
          nMessage("Node `", stochNodesNames[i], "` has a value of NA or NaN even after running `simulate`.", level = WARN)
        }
      }
      lp <- model$calculate(stochNodes[i])
      if (is_na(lp)) {
        nMessage("Node `", stochNodesNames[i], "` has a logProb of NA or NaN.", level = WARN)
      } else {
        if (lp < -1e12) {
          nMessage("Node `", stochNodesNames[i], "` logProb is ", lp, ".", level = WARN)
        }
      }
    }
  )
)
