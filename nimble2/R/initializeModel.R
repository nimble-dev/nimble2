initializeModel <- nimbleFunction(
  name = "initializeModel",
  setup = function(model, silent = FALSE) {
    RHSonlyVars <- model$getNodes(includeRHSonly = TRUE, RHSonlyOnly = TRUE)
    RHSonlyVarsNames <- unlist(lapply(RHSonlyVars, \(x) x$toVarChars()))
    nRHS <- length(RHSonlyVarsNames)

    nodes <- model$getNodes(nodesAsChars = TRUE, .sort = TRUE)
    nNodes <- length(nodes)

    stochNodes <- model$getNodes(stochOnly = TRUE, includeData = FALSE, nodesAsChars = TRUE)
    determNodes <- model$getNodes(determOnly = TRUE, nodesAsChars = TRUE)

    typeCode <- rep(2, nNodes) # dataNodes
    typeCode[nodes %in% determNodes] <- 1
    typeCode[nodes %in% stochNodes] <- 3

    if (nRHS == 0) {
      RHSonlyVars <- nodes[1] # Placeholder: NULL node case would prevent compilation.
      # Needs to be vectors for compilation and `|> setNimType(list(nDim = 1, type = "character"))` not working.
      RHSonlyVarsNames <- rep("a", 2) #  "a" |> setNimType(list(nDim = 1, type = "character"))
    }
    if (nRHS == 1) {
      RHSonlyVarsNames <- c(RHSonlyVarsNames, "a")
    }
  },
  run = function() {
    if (nRHS > 0) {
      for (i in 1:nRHS) {
        check_rhs(i)
      }
    }
    if (nNodes > 0) { # This should never not be the case.
      for (i in 1:nNodes) {
        if (typeCode[i] == 1) {
          initialize_determ(i)
        } else {
          if (typeCode[i] == 2) {
            initialize_data(i)
          } else {
            initialize_stoch_nondata(i)
          }
        }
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
      model$calculate(nodes[i])
      if (any_na(values(model, nodes[i], mode = "node"))) {
        nMessage("Deterministic node `", nodes[i], "` has a value of NA or NaN even after running `calculate`.", level = WARN)
      }
    },
    initialize_data = function(i = "integerScalar") {
      if (any_na(values(model, nodes[i], mode = "node"))) {
        nMessage("Data node `", nodes[i], "` has a value of NA or NaN.", level = WARN)
      }
      lp <- model$calculate(nodes[i])
      if (is_na(lp)) {
        nMessage("Data node `", nodes[i], "` has a logProb of NA or NaN.", level = WARN)
      } else {
        if (lp < -1e12) {
          nMessage("Data node `", nodes[i], "` logProb is ", lp, ".", level = WARN)
        }
      }
    },
    initialize_stoch_nondata = function(i = "integerScalar") {
      if (any_na(values(model, nodes[i], mode = "node"))) {
        model$simulate(nodes[i], includeData = TRUE)
        if (any_na(values(model, nodes[i], mode = "node"))) {
          nMessage("Node `", nodes[i], "` has a value of NA or NaN even after running `simulate`.", level = WARN)
        }
      }
      lp <- model$calculate(nodes[i])
      if (is_na(lp)) {
        nMessage("Node `", nodes[i], "` has a logProb of NA or NaN.", level = WARN)
      } else {
        if (lp < -1e12) {
          nMessage("Node `", nodes[i], "` logProb is ", lp, ".", level = WARN)
        }
      }
    }
  )
)
