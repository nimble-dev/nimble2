###### 	KEYWORD PROCESSING OBJECTS


### 		CLASSES

# keywordInfoClass is a class which contains the processor for each keyword
keywordInfoClass <- setRefClass("keywordInfoClass",
  fields = list(
    keyword = "ANY",
    processor = "ANY"
  )
)

# setupCodeTemplate system:
# This provides a system in keyword replacement to insert new setup code and
# new init code into a nimbleFunction class, which will become an nClass.
#
# For example, mymodel$calculate(mynodes) may be transformed into
# mymodel$calculate(mynodes_instr) where the names (mymodel, mynodes)
# must be used in a substitute step into a template, and the names
# constructed may be long based on argument code, and the in this case
# a line of new setup code would create mynodes_instr.
#
# In nimble, there only the new setup code, not new init code. And any
# setup code would involve creating a new setup output. So the primary setup
# output also served as a unique key to determine if the same setup code need
# had already been created based on a previous line of source code.
#
# Now there are two new needs:
# 1. An unique key itself. While this might often be the name of a new setup output,
# .   it need not be and need not represent a setup output. This is useful because
# .   a particular setupCodeTemplate may create new setup code, and/or new init code,
#    and (especially in the latter case) may not even create a new object.
# 2. The names need to be available across these steps. For example, new init code
# .   might need to know the name of a new setup output.
#
# Hence here we will make setupCodeTemplates work differently. Previously they were
# reference classes, with fields that held functions (unique to each one), but that meant
# they could not access other functions because only actual methods are given that scoping.
# R6 classes would make this a little easier but still fussy in that assigning a new function
# as a member field would require manually setting that functions environment for it to
# find other functions. So instead of these powerful class tools, we use simple environments,
# which are sufficient and easier in this case.
#
# Supported elements in a setupCodeTemplate:
# - makeID(argList, ...): make a unique ID. Defaults to the first name returned from makeSetupNames,
# .  or name of first field returned from makeFields, or an error if both are empty.
# - makeSetupNames(argList, ...): make names for new setup outputs. Defaults to character(0)
# .  (One of makeID or makeSetupNames must be provided.)
# - makeFields(argList, ...): make named list of new fields for an nClass. These will be
# .  fields needed in new init code. Defaults to list()
# - makeSetupCodeSubList(newSetupNames, argList, ...): make a named list of substitutions for the setup code template. Defaults to list()
# - setupCodeTemplate: a code object for substitution from makeSetupCodeSubList. Not used if NULL.
# - makeInitCodeSubList(newFields, newSetupNames, argList, ...): make a named list of substitutions for the init code template. Defaults to list()
# - initCodeTemplate: a code object for substitution from makeInitCodeSubList. Not used if NULL.
setupCodeTemplate <- function(...) {
  args <- list(...)
  if (is.null(args$makeSetupNames)) {
    args$makeSetupNames <- \(argList, ...) character()
  }
  if (is.null(args$makeID)) {
    args$makeID <- \(argList, ...) {
      ans <- makeSetupNames(argList, ...)
      if (length(ans) == 0) {
        ans <- makeFields(argList, ...) |> names()
      }
      if (length(ans) == 0) {
        stop("setupCodeTemplate must have at least one of makeID, makeSetupNames, or the names from makeFields be non-empty.")
      }
      ans[1]
    }
  }
  if (is.null(args$makeFields)) {
    args$makeFields <- \(argList, ...) list()
  }
  if (is.null(args$makeSetupCodeSubList)) {
    args$makeSetupCodeSubList <- \(newSetupNames, argList, ...) list()
  }
  if (is.null(args$makeInitCodeSubList)) {
    args$makeInitCodeSubList <- \(newFields, newSetupNames, argList, ...) list()
  }
  env <- new.env(parent = parent.frame())
  for (nm in names(args)) {
    env[[nm]] <- args[[nm]]
    if (is.function(env[[nm]])) {
      environment(env[[nm]]) <- env
    }
  }
  return(env)
}

### KEYWORD INFO OBJECTS

d_gamma_keywordInfo <- keywordInfoClass(
  keyword = "dgamma",
  processor = function(code, nfProc, RCfunProc) {
    code <- handleScaleAndRateForGamma(code)
    return(code)
  }
)

pq_gamma_keywordInfo <- keywordInfoClass(
  keyword = "pq_gamma",
  processor = function(code, nfProc, RCfunProc) {
    code <- handleScaleAndRateForGamma(code)
    return(code)
  }
)

rgamma_keywordInfo <- keywordInfoClass(
  keyword = "rgamma",
  processor = function(code, nfProc, RCfunProc) {
    code <- handleScaleAndRateForGamma(code)
    return(code)
  }
)

d_exp_nimble_keywordInfo <- keywordInfoClass(
  keyword = "dexp_nimble",
  processor = function(code, nfProc, RCfunProc) {
    code <- handleScaleAndRateForExpNimble(code)
    return(code)
  }
)

pq_exp_nimble_keywordInfo <- keywordInfoClass(
  keyword = "pq_exp_nimble",
  processor = function(code, nfProc, RCfunProc) {
    code <- handleScaleAndRateForExpNimble(code)
    return(code)
  }
)

rexp_nimble_keywordInfo <- keywordInfoClass(
  keyword = "rexp_nimble",
  processor = function(code, nfProc, RCfunProc) {
    code <- handleScaleAndRateForExpNimble(code)
    return(code)
  }
)

besselK_keywordInfo <- keywordInfoClass(
  keyword = "besselK",
  processor = function(code, nfProc, RCfunProc) {
    expon.scaledArg <- code$expon.scaled
    if (is.null(expon.scaledArg)) {
      expon.scaledArg <- FALSE
    }
    if (is.numeric(expon.scaledArg) || is.logical(expon.scaledArg)) {
      code$expon.scaled <- 1 + as.logical(expon.scaledArg)
    } else {
      code$expon.scaled <- substitute(1 + A, list(A = expon.scaledArg))
    }
    return(code)
  }
)

nimSeq_keywordInfo <- keywordInfoClass(
  keyword = "nimSeq",
  processor = function(code, nfProc, RCfunProc) {
    useBy <- !isCodeArgBlank(code, "by")
    useLen <- !isCodeArgBlank(code, "length.out")
    if (useBy && useLen) {
      newRunCode <- substitute(nimSeqByLen(FROM, 0, BY, LEN), list(FROM = code$from, BY = code$by, LEN = code$length.out))
    } else {
      if (useLen) {
        newRunCode <- substitute(nimSeqLen(FROM, TO, 0, LEN), list(FROM = code$from, TO = code$to, LEN = code$length.out))
      } else {
        byVal <- if (useBy) code$by else 1 ## default by = 1
        newRunCode <- substitute(nimSeqBy(FROM, TO, BY, 0), list(FROM = code$from, TO = code$to, BY = byVal))
      }
    }
    return(newRunCode)
  }
)

getParam_keywordInfo <- keywordInfoClass(
  keyword = "getParam",
  processor = function(code, nfProc, RCfunProc) {
    if (!isCodeArgBlank(code, "nodeFunction")) {
      return(code)
    }
    errorContext <- deparse(code)
    nodeFunVec_ArgList <- list(
      model = code$model, nodes = code$node, param = code$param,
      includeData = TRUE, sortUnique = TRUE, errorContext = errorContext
    )
    if (!isCodeArgBlank(code, "nodeFunctionIndex")) { ## new case: calculate(myNodeFunctionVector, nodeFunctionIndex = i), if myNodeFunctionVector was hand-created in setup code
      if (!isCodeArgBlank(code, "nodes")) {
        stop("nodes argument cannot be provided to getParam if nodeFunctionIndex is specified")
      }
      return(code) ## no modification needed!
    }

    if (isCodeArgBlank(code, "model")) {
      stop("model argument missing from getParam, with no accessor argument supplied")
    }
    if (isCodeArgBlank(code, "node")) {
      stop("node argument missing from getParam, with no accessor argument supplied")
    }

    useNodeFunctionVectorByIndex <- FALSE
    if (hasBracket(nodeFunVec_ArgList$nodes)) { ## like calculate(model, nodes[i]), which could have started as model$calculate(nodes[i])
      useNodeFunctionVectorByIndex <- TRUE
      if (length(nodeFunVec_ArgList$nodes) != 3) stop(paste0("Problem with ", deparse(code), ". If you need to index on the nodes argument there should be only one index."))
      nodesIndexExpr <- nodeFunVec_ArgList$nodes[[3]]
      nodeFunVec_ArgList$nodes <- nodeFunVec_ArgList$nodes[[2]]
      nodeFunVec_ArgList$sortUnique <- FALSE
    }

    ## This is main case (regular mode), including without derivs at all
    #  and with buildDerivs but not nimDerivs(model$calculate...)
    nodeFunName <- nodeInstrList_SetupTemplate$makeSetupNames(nodeFunVec_ArgList)[1]
    # nodeFunFieldName <- nodeInstrList_SetupTemplate$makeFieldName(nodeFunVec_ArgList)
    addNecessarySetupAndInitCode(nodeInstrList_SetupTemplate, nodeFunVec_ArgList, nfProc)

    paramFields <- paramID_SetupTemplate$makeFields(nodeFunVec_ArgList)
    paramIDname <- names(paramFields)[1]
    nodeFunVec_ArgList$instrListName <- as.name(nodeFunName)
    addNecessarySetupAndInitCode(paramID_SetupTemplate, nodeFunVec_ArgList, nfProc)

    # Determine the type for "nAs", based on first instance.
    modelObj <- eval(code$model, envir = nfProc$instances[[1]])
    nodeObj <- eval(nodeFunVec_ArgList$nodes, envir = nfProc$instances[[1]]) # without any [i]
    paramObj <- eval(code$param, envir = nfProc$instances[[1]])
    nodeRange <- nimbleModel::getNodes(modelObj, nodeObj)
    dist <- modelObj$getDistribution(nodeRange[[1]])
    distInfo <- nimbleModel::getDistributionInfo(dist)
    paramType <- distInfo$types[[paramObj]]
    nDim <- paramType$nDim
    targetType <- paste0("double(", nDim, ")")

    # getParam(model, nodes) uses the first node, which is step 1 of the instrList.
    # The paramID is found from the first node (see paramID_SetupTemplate), so with nodes[i]
    # all nodes must have the same paramID for `param`.
    newRunCode <- substitute(
      nAs(model_getParam_indexed(MODEL, NODEFUNVEC_NAME, STEP, PARAMID), targetType),
      list(
        MODEL = code$model, NODEFUNVEC_NAME = as.name(nodeFunName),
        STEP = if (useNodeFunctionVectorByIndex) nodesIndexExpr else 1L,
        PARAMID = as.name(paramIDname),
        targetType = targetType
      )
    )

    # nodeFunName <- nodeFunctionVector_SetupTemplate$makeName(nodeFunVec_ArgList)

    # if (isCodeArgBlank(code, "param")) {
    #   stop("'param' argument missing from 'getParam', with no accessor argument supplied")
    # }

    # ## Avoid situations where user has syntax from run code in `param` or of getting anything from global env (issue 1344).
    # paramVars <- all.vars(code$param)
    # wh <- which(!paramVars %in% nfProc$setupSymTab$getSymbolNames())
    # if (length(wh)) {
    #   stop("`param` argument in `getParam` contains variables not found in setup code: ", paste(paramVars[wh], collapse = ", "), ".")
    # }

    # paramInfo_ArgList <- list(model = code$model, node = nodeFunVec_ArgList$nodes, param = code$param, hasIndex = useNodeFunctionVectorByIndex) ## use nodeFunVec_ArgList$nodes instead of code$node because nodeFunVec_ArgList$nodes may have been updated if code$nodes has a run-time index.  In that case the paramID will be vector

    # paramInfoName <- paramInfo_SetupTemplate$makeName(paramInfo_ArgList)
    # paramIDname <- paramInfo_SetupTemplate$makeOtherNames(paramInfoName, paramInfo_ArgList)

    # addNecessarySetupCode(nodeFunName, nodeFunVec_ArgList, nodeFunctionVector_SetupTemplate, nfProc)
    # addNecessarySetupCode(paramInfoName, paramInfo_ArgList, paramInfo_SetupTemplate, nfProc)
    # if (!useNodeFunctionVectorByIndex) {
    #   newRunCode <- substitute(
    #     getParam(nodeFunction = NODEFUNVEC_NAME, paramID = PARAMID_NAME, paramInfo = PARAMINFO_NAME),
    #     list(NODEFUNVEC_NAME = as.name(nodeFunName), PARAMID_NAME = as.name(paramIDname), PARAMINFO_NAME = as.name(paramInfoName))
    #   )
    # } else {
    #   newRunCode <- substitute(
    #     getParam(nodeFunction = NODEFUNVEC_NAME, paramID = PARAMID_NAME, paramInfo = PARAMINFO_NAME, nodeFunctionIndex = NODEFUNVECINDEX),
    #     list(NODEFUNVEC_NAME = as.name(nodeFunName), PARAMID_NAME = as.name(paramIDname), PARAMINFO_NAME = as.name(paramInfoName), NODEFUNVECINDEX = nodesIndexExpr)
    #   )
    # }

    return(newRunCode)
  }
)

getBound_keywordInfo <- keywordInfoClass(
  keyword = "getBound",
  processor = function(code, nfProc, RCfunProc) {
    if (!isCodeArgBlank(code, "nodeFunction")) {
      return(code)
    }
    errorContext <- deparse(code)
    nodeFunVec_ArgList <- list(
      model = code$model, nodes = code$node, bound = code$bound,
      includeData = TRUE, sortUnique = TRUE, errorContext = errorContext
    )
    if (!isCodeArgBlank(code, "nodeFunctionIndex")) { ## new case: calculate(myNodeFunctionVector, nodeFunctionIndex = i), if myNodeFunctionVector was hand-created in setup code
      if (!isCodeArgBlank(code, "nodes")) {
        stop("nodes argument cannot be provided to getBound if nodeFunctionIndex is specified")
      }
      return(code) ## no modification needed!
    }

    if (isCodeArgBlank(code, "model")) {
      stop("model argument missing from getBound, with no accessor argument supplied")
    }
    if (isCodeArgBlank(code, "node")) {
      stop("node argument missing from getBound, with no accessor argument supplied")
    }

    useNodeFunctionVectorByIndex <- FALSE
    if (hasBracket(nodeFunVec_ArgList$nodes)) { ## like getBound(model, nodes[i]), which could have started as model$calculate(nodes[i])
      useNodeFunctionVectorByIndex <- TRUE
      if (length(nodeFunVec_ArgList$nodes) != 3) {
        stop(paste0("Problem with ", deparse(code), ". If you need to index on the nodes argument there should be only one index."))
      }
      nodesIndexExpr <- nodeFunVec_ArgList$nodes[[3]]
      nodeFunVec_ArgList$nodes <- nodeFunVec_ArgList$nodes[[2]]
      nodeFunVec_ArgList$sortUnique <- FALSE
    }

    ## This is main case (regular mode), including without derivs at all
    #  and with buildDerivs but not nimDerivs(model$calculate...)
    nodeFunName <- nodeInstrList_SetupTemplate$makeSetupNames(nodeFunVec_ArgList)[1]
    # nodeFunFieldName <- nodeInstrList_SetupTemplate$makeFieldName(nodeFunVec_ArgList)
    addNecessarySetupAndInitCode(nodeInstrList_SetupTemplate, nodeFunVec_ArgList, nfProc)

    boundIDname <- boundID_SetupTemplate$makeSetupNames(nodeFunVec_ArgList)[1]
    addNecessarySetupAndInitCode(boundID_SetupTemplate, nodeFunVec_ArgList, nfProc)

    # getBound(model, nodes) uses the first node, which is step 1 of the instrList.
    newRunCode <- substitute(
      model_getBound_indexed(MODEL, NODEFUNVEC_NAME, STEP, BOUNDID),
      list(
        MODEL = code$model, NODEFUNVEC_NAME = as.name(nodeFunName),
        STEP = if (useNodeFunctionVectorByIndex) nodesIndexExpr else 1L,
        BOUNDID = as.name(boundIDname)
      )
    )

    # nodeFunName <- nodeFunctionVector_SetupTemplate$makeName(nodeFunVec_ArgList)

    # if (isCodeArgBlank(code, "bound")) {
    #   stop("'bound' argument missing from 'getBound', with no accessor argument supplied")
    # }
    # boundInfo_ArgList <- list(model = code$model, node = nodeFunVec_ArgList$nodes, bound = code$bound) ## use nodeFunVec_ArgList$nodes instead of code$node because nodeFunVec_ArgList$nodes may have been updated if code$nodes has a run-time index.  In that case the boundID will be vector
    # boundInfoName <- boundInfo_SetupTemplate$makeName(boundInfo_ArgList)
    # boundIDname <- boundInfo_SetupTemplate$makeOtherNames(boundInfoName, boundInfo_ArgList)

    # addNecessarySetupCode(nodeFunName, nodeFunVec_ArgList, nodeFunctionVector_SetupTemplate, nfProc)
    # addNecessarySetupCode(boundInfoName, boundInfo_ArgList, boundInfo_SetupTemplate, nfProc)
    # if (!useNodeFunctionVectorByIndex) {
    #   newRunCode <- substitute(
    #     getBound(nodeFunction = NODEFUNVEC_NAME, boundID = BOUNDID_NAME, boundInfo = BOUNDINFO_NAME),
    #     list(NODEFUNVEC_NAME = as.name(nodeFunName), BOUNDID_NAME = as.name(boundIDname), BOUNDINFO_NAME = as.name(boundInfoName))
    #   )
    # } else {
    #   newRunCode <- substitute(
    #     getBound(nodeFunction = NODEFUNVEC_NAME, boundID = BOUNDID_NAME, boundInfo = BOUNDINFO_NAME, nodeFunctionIndex = NODEFUNVECINDEX),
    #     list(NODEFUNVEC_NAME = as.name(nodeFunName), BOUNDID_NAME = as.name(boundIDname), BOUNDINFO_NAME = as.name(boundInfoName), NODEFUNVECINDEX = nodesIndexExpr)
    #   )
    # }

    return(newRunCode)
  }
)

calculate_keywordInfo <- keywordInfoClass(
  keyword = "calculate",
  processor = function(code, nfProc, RCfunProc) {
    # Probably deprecate with warning or error:
    if (!isCodeArgBlank(code, "nodeFxnVector")) {
      return(code)
    }
    errorContext <- deparse(code)

    buildDerivs <- FALSE
    withDerivsOutputOnly <- FALSE
    # To-do:
    if (isTRUE(getNimbleOption("enableDerivs"))) {
      derivControl <- environment(nfProc$nfGenerator)$buildDerivs[[RCfunProc$name]]
      ## There are two cases.
      ## If buildDerivs has an entry, then derivatives are enabled either
      ## explicitly or because of a nimDerivs(model$calculate), i.e. a direct line into derivs for just a model calculation.
      ##
      ## These need to be disambiguated for use below to choose the right setup template case
      buildDerivs <- !is.null(derivControl) | !is.null(code$wrt)
      withDerivsOutputOnly <- buildDerivs & is.null(code$wrt) ## This is the case of *not* nimDerivs(model$calculate)
    }

    nodeFunVec_ArgList <- list(
      model = code$model, nodes = code$nodes, wrtNodes = code$wrt,
      includeData = TRUE, sortUnique = TRUE, errorContext = errorContext
    )

    ##
    # This goes with nodeFxnVector above: deprecate and error-trap
    if (!isCodeArgBlank(code, "nodeFunctionIndex")) { ## new case: calculate(myNodeFunctionVector, nodeFunctionIndex = i), if myNodeFunctionVector was hand-created in setup code
      if (!isCodeArgBlank(code, "nodes")) {
        stop("nodes argument cannot be provided to calculate if nodeFunctionIndex is specified")
      }
      return(code) ## no modification needed!
    }
    if (isCodeArgBlank(code, "model")) {
      stop("model argument missing from calculate, with no accessor argument supplied")
    }
    if (isCodeArgBlank(code, "nodes")) {
      # No nodes means the whole model.
      nodeFunName <- allNodesInstrList_SetupTemplate$makeSetupNames(nodeFunVec_ArgList)[1]
      addNecessarySetupAndInitCode(allNodesInstrList_SetupTemplate, nodeFunVec_ArgList, nfProc)
      return(substitute(
        model_calculate(MODEL, NODEFUNVEC_NAME),
        list(MODEL = code$model, NODEFUNVEC_NAME = as.name(nodeFunName))
      ))
    }
    useNodeFunctionVectorByIndex <- FALSE
    if (hasBracket(nodeFunVec_ArgList$nodes)) { ## like calculate(model, nodes[i]), which could have started as model$calculate(nodes[i])
      if (buildDerivs) {
        stop(paste0(
          "Derivatives for an indexed node are not allowed.\n",
          "Use nimDerivs(model$calculate(nodes), ...) instead of \n",
          "nimDerivs(model$calculate(nodes[i]).\n"
        ))
      }
      useNodeFunctionVectorByIndex <- TRUE
      if (length(nodeFunVec_ArgList$nodes) != 3) {
        stop(paste0(
          "Problem with ",
          deparse(code),
          ". If you need to index on the nodes argument there should be only one index."
        ))
      }
      nodesIndexExpr <- nodeFunVec_ArgList$nodes[[3]]
      nodeFunVec_ArgList$nodes <- nodeFunVec_ArgList$nodes[[2]]
      nodeFunVec_ArgList$sortUnique <- FALSE
    }

    if (!withDerivsOutputOnly) {
      ## This is main case (regular mode), including without derivs at all
      #  and with buildDerivs but not nimDerivs(model$calculate...)
      nodeFunName <- nodeInstrList_SetupTemplate$makeSetupNames(nodeFunVec_ArgList)[1]
      # nodeFunFieldName <- nodeInstrList_SetupTemplate$makeFieldName(nodeFunVec_ArgList)
      addNecessarySetupAndInitCode(nodeInstrList_SetupTemplate, nodeFunVec_ArgList, nfProc)
    } else {
      # To-do: some derivs cases:
      nodeFunName <- nodeFunctionVector_WithDerivsOutput_SetupTemplate$makeName(nodeFunVec_ArgList)
      addNecessarySetupCode(nodeFunName, nodeFunVec_ArgList, nodeFunctionVector_WithDerivsOutput_SetupTemplate, nfProc)
    }
    if (!useNodeFunctionVectorByIndex) {
      # Regular use:
      newRunCode <- substitute(
        model_calculate(MODEL, NODEFUNVEC_NAME),
        list(MODEL = code$model, NODEFUNVEC_NAME = as.name(nodeFunName))
      )
    } else {
      # model$calculate(nodes[i]): the i-th node of the instrList
      newRunCode <- substitute(
        model_calculate_indexed(MODEL, NODEFUNVEC_NAME, NODEFUNVECINDEX),
        list(MODEL = code$model, NODEFUNVEC_NAME = as.name(nodeFunName), NODEFUNVECINDEX = nodesIndexExpr)
      )
    }
    return(newRunCode)
  }
)

calculateDiff_keywordInfo <- keywordInfoClass(
  keyword = "calculateDiff",
  processor = function(code, nfProc, RCfunProc) {
    # Probably deprecate with warning or error:
    if (!isCodeArgBlank(code, "nodeFxnVector")) {
      return(code)
    }
    errorContext <- deparse(code)
    nodeFunVec_ArgList <- list(
      model = code$model, nodes = code$nodes,
      includeData = TRUE, sortUnique = TRUE,
      errorContext = errorContext
    )
    # This goes with nodeFxnVector above: deprecate and error-trap
    if (!isCodeArgBlank(code, "nodeFunctionIndex")) { ## new case: calculate(myNodeFunctionVector, nodeFunctionIndex = i), if myNodeFunctionVector was hand-created in setup code
      if (!isCodeArgBlank(code, "nodes")) {
        stop("nodes argument cannot be provided to calculateDiff if nodeFunctionIndex is specified")
      }
      return(code) ## no modification needed!
    }

    if (isCodeArgBlank(code, "model")) {
      stop("model argument missing from calculateDiff, with no accessor argument supplied")
    }
    if (isCodeArgBlank(code, "nodes")) {
      # No nodes means the whole model.
      nodeFunName <- allNodesInstrList_SetupTemplate$makeSetupNames(nodeFunVec_ArgList)[1]
      addNecessarySetupAndInitCode(allNodesInstrList_SetupTemplate, nodeFunVec_ArgList, nfProc)
      return(substitute(
        model_calculateDiff(MODEL, NODEFUNVEC_NAME),
        list(MODEL = code$model, NODEFUNVEC_NAME = as.name(nodeFunName))
      ))
    }
    useNodeFunctionVectorByIndex <- FALSE
    if (hasBracket(nodeFunVec_ArgList$nodes)) { ## like calculate(model, nodes[i]), which could have started as model$calculate(nodes[i])
      useNodeFunctionVectorByIndex <- TRUE
      if (length(nodeFunVec_ArgList$nodes) != 3) stop(paste0("Problem with ", deparse(code), ". If you need to index on the nodes argument there should be only one index."))
      nodesIndexExpr <- nodeFunVec_ArgList$nodes[[3]]
      nodeFunVec_ArgList$nodes <- nodeFunVec_ArgList$nodes[[2]]
      nodeFunVec_ArgList$sortUnique <- FALSE
    }

    nodeFunName <- nodeInstrList_SetupTemplate$makeSetupNames(nodeFunVec_ArgList)[1]
    # nodeFunFieldName <- nodeInstrList_SetupTemplate$makeFieldName(nodeFunVec_ArgList)
    addNecessarySetupAndInitCode(nodeInstrList_SetupTemplate, nodeFunVec_ArgList, nfProc)

    if (!useNodeFunctionVectorByIndex) {
      newRunCode <- substitute(
        model_calculateDiff(MODEL, NODEFUNVEC_NAME),
        list(MODEL = code$model, NODEFUNVEC_NAME = as.name(nodeFunName))
      )
    } else {
      # model$calculateDiff(nodes[i]): the i-th node of the instrList
      newRunCode <- substitute(
        model_calculateDiff_indexed(MODEL, NODEFUNVEC_NAME, NODEFUNVECINDEX),
        list(MODEL = code$model, NODEFUNVEC_NAME = as.name(nodeFunName), NODEFUNVECINDEX = nodesIndexExpr)
      )
    }
    return(newRunCode)
  }
)

simulate_keywordInfo <- keywordInfoClass(
  keyword = "simulate",
  processor = function(code, nfProc, RCfunProc) {
    # Probably deprecate with warning or error:
    if (!isCodeArgBlank(code, "nodeFxnVector")) {
      return(substitute(simulate(nodeFxnVector = NODEFXNVECTOR), list(NODEFXNVECTOR = code$nodeFxnVector)))
    }
    errorContext <- deparse1(code)

    nodeFunVec_ArgList <- list(
      model = code$model, nodes = code$nodes,
      includeData = code$includeData, sortUnique = TRUE,
      errorContext = errorContext
    )

    # This goes with nodeFxnVector above: deprecate and error-trap
    if (!isCodeArgBlank(code, "nodeFunctionIndex")) { ## new case: calculate(myNodeFunctionVector, nodeFunctionIndex = i), if myNodeFunctionVector was hand-created in setup code
      if (!isCodeArgBlank(code, "nodes")) {
        stop("nodes argument cannot be provided to simulate if nodeFunctionIndex is specified")
      }
      return(code) ## no modification needed!
    }
    if (isCodeArgBlank(code, "model")) {
      stop("model argument missing from simulate, with no accessor argument supplied")
    }
    if (isCodeArgBlank(code, "nodes")) {
      # No nodes means the whole model.
      nodeFunName <- allNodesInstrList_SetupTemplate$makeSetupNames(nodeFunVec_ArgList)[1]
      addNecessarySetupAndInitCode(allNodesInstrList_SetupTemplate, nodeFunVec_ArgList, nfProc)
      return(substitute(
        model_simulate(MODEL, NODEFUNVEC_NAME),
        list(MODEL = code$model, NODEFUNVEC_NAME = as.name(nodeFunName))
      ))
    }
    useNodeFunctionVectorByIndex <- FALSE
    if (hasBracket(nodeFunVec_ArgList$nodes)) { ## like calculate(model, nodes[i]), which could have started as model$calculate(nodes[i])
      useNodeFunctionVectorByIndex <- TRUE
      if (length(nodeFunVec_ArgList$nodes) != 3) stop(paste0("Problem with ", deparse(code), ". If you need to index on the nodes argument there should be only one index."))
      nodesIndexExpr <- nodeFunVec_ArgList$nodes[[3]]
      nodeFunVec_ArgList$nodes <- nodeFunVec_ArgList$nodes[[2]]
      nodeFunVec_ArgList$sortUnique <- FALSE
      # With indexed nodes, i refers to positions in nodes itself, so includeData can't
      # change which nodes are used: it is ignored, and data nodes in nodes are simulated.
      # The instrList is the same as for calculate(model, nodes[i]).
      # Unless includeData is a literal TRUE, setup code warns if nodes includes data nodes.
      if (!isTRUE(nodeFunVec_ArgList$includeData)) {
        addNecessarySetupAndInitCode(simulateIndexedDataCheck_SetupTemplate, nodeFunVec_ArgList, nfProc)
      }
      nodeFunVec_ArgList$includeData <- TRUE
    }

    nodeFunName <- nodeInstrList_SetupTemplate$makeSetupNames(nodeFunVec_ArgList)[1]
    # nodeFunFieldName <- nodeInstrList_SetupTemplate$makeFieldName(nodeFunVec_ArgList)
    addNecessarySetupAndInitCode(nodeInstrList_SetupTemplate, nodeFunVec_ArgList, nfProc)

    if (!useNodeFunctionVectorByIndex) {
      newRunCode <- substitute(
        model_simulate(MODEL, NODEFUNVEC_NAME),
        list(MODEL = code$model, NODEFUNVEC_NAME = as.name(nodeFunName))
      )
    } else {
      # model$simulate(nodes[i]): the i-th node of the instrList
      newRunCode <- substitute(
        model_simulate_indexed(MODEL, NODEFUNVEC_NAME, NODEFUNVECINDEX),
        list(MODEL = code$model, NODEFUNVEC_NAME = as.name(nodeFunName), NODEFUNVECINDEX = nodesIndexExpr)
      )
    }
    return(newRunCode)
  }
)

getLogProb_keywordInfo <- keywordInfoClass(
  keyword = "getLogProb",
  processor = function(code, nfProc, RCfunProc) {
    # Probably deprecate with warning or error:
    if (!isCodeArgBlank(code, "nodeFxnVector")) {
      return(code)
    }
    errorContext <- deparse(code)
    nodeFunVec_ArgList <- list(
      model = code$model, nodes = code$nodes,
      includeData = TRUE, sortUnique = TRUE,
      errorContext = errorContext
    )
    # This goes with nodeFxnVector above: deprecate and error-trap
    if (!isCodeArgBlank(code, "nodeFunctionIndex")) { ## new case: calculate(myNodeFunctionVector, nodeFunctionIndex = i), if myNodeFunctionVector was hand-created in setup code
      if (!isCodeArgBlank(code, "nodes")) {
        stop("nodes argument cannot be provided to getLogProb if nodeFunctionIndex is specified")
      }
      return(code) ## no modification needed!
    }
    if (isCodeArgBlank(code, "model")) {
      stop("model argument missing from getLogProb, with no accessor argument supplied")
    }
    if (isCodeArgBlank(code, "nodes")) {
      # No nodes means the whole model.
      nodeFunName <- allNodesInstrList_SetupTemplate$makeSetupNames(nodeFunVec_ArgList)[1]
      addNecessarySetupAndInitCode(allNodesInstrList_SetupTemplate, nodeFunVec_ArgList, nfProc)
      return(substitute(
        model_getLogProb(MODEL, NODEFUNVEC_NAME),
        list(MODEL = code$model, NODEFUNVEC_NAME = as.name(nodeFunName))
      ))
    }
    useNodeFunctionVectorByIndex <- FALSE
    if (hasBracket(nodeFunVec_ArgList$nodes)) { ## like calculate(model, nodes[i]), which could have started as model$calculate(nodes[i])
      useNodeFunctionVectorByIndex <- TRUE
      if (length(nodeFunVec_ArgList$nodes) != 3) stop(paste0("Problem with ", deparse(code), ". If you need to index on the nodes argument there should be only one index."))
      nodesIndexExpr <- nodeFunVec_ArgList$nodes[[3]]
      nodeFunVec_ArgList$nodes <- nodeFunVec_ArgList$nodes[[2]]
      nodeFunVec_ArgList$sortUnique <- FALSE
    }

    nodeFunName <- nodeInstrList_SetupTemplate$makeSetupNames(nodeFunVec_ArgList)[1]
    # nodeFunFieldName <- nodeInstrList_SetupTemplate$makeFieldName(nodeFunVec_ArgList)
    addNecessarySetupAndInitCode(nodeInstrList_SetupTemplate, nodeFunVec_ArgList, nfProc)

    if (!useNodeFunctionVectorByIndex) {
      newRunCode <- substitute(
        model_getLogProb(MODEL, NODEFUNVEC_NAME),
        list(MODEL = code$model, NODEFUNVEC_NAME = as.name(nodeFunName))
      )
    } else {
      # model$getLogProb(nodes[i]): the i-th node of the instrList
      newRunCode <- substitute(
        model_getLogProb_indexed(MODEL, NODEFUNVEC_NAME, NODEFUNVECINDEX),
        list(MODEL = code$model, NODEFUNVEC_NAME = as.name(nodeFunName), NODEFUNVECINDEX = nodesIndexExpr)
      )
    }
    return(newRunCode)
  }
)

values_keywordInfo <- keywordInfoClass(
  keyword = "values",
  processor = function(code, nfProc, RCfunProc) {
    # To-do: handle the case of blank nodes (default all nodes)
    # Probably deprecate with warning or error:
    if (!isCodeArgBlank(code, "accessor")) {
      return(code)
    }
    if (isCodeArgBlank(code, "model")) {
      stop("model argument missing from values call, with no accessor argument supplied")
    }

    if (isCodeArgBlank(code, "nodes")) {
      stop("Missing nodes argument in values(model) is not yet implemented.")
    }

    # mode is a compile-time choice of what nodes[i] means:
    # "raw" (default): entry i of nodes; "scalar": element i of the flattened values;
    # "node": node i, in sorted order as for calculate(model, nodes[i]).
    mode <- if (isCodeArgBlank(code, "mode")) "raw" else code$mode
    if (!(is.character(mode) && length(mode) == 1 && mode %in% c("raw", "scalar", "node"))) {
      stop(paste0("Problem with ", deparse(code), ". mode must be a literal \"raw\", \"scalar\", or \"node\"."))
    }
    if (mode == "node") {
      # Node mode uses an instrList (made and checked in setup code) and the model's
      # per-node getValues/setValues, not a multiCopier.
      # values(model, nodes[i], mode = "node") is node i; values(model, nodes, mode = "node")
      # is all the nodes, in the same (sorted) order.
      indexed <- hasBracket(code$nodes)
      if (indexed && length(code$nodes) != 3) {
        stop(paste0("Problem with ", deparse(code), ". If you need to index on the nodes argument there should be only one index."))
      }
      # These arguments match those of calculate(model, nodes[i]), so the instrList is shared.
      # The unindexed case uses the same instrList as the indexed case, so they always agree.
      instrList_ArgList <- list(
        model = code$model, nodes = if (indexed) code$nodes[[2]] else code$nodes, wrtNodes = NULL,
        includeData = TRUE, sortUnique = FALSE
      )
      instrListName <- nodeInstrList_SetupTemplate$makeSetupNames(instrList_ArgList)[1]
      addNecessarySetupAndInitCode(nodeInstrList_SetupTemplate, instrList_ArgList, nfProc)
      addNecessarySetupAndInitCode(valuesNodeCheck_SetupTemplate, instrList_ArgList, nfProc)
      if (indexed) {
        newRunCode <- substitute(
          model_values_indexed_(MODEL, INSTRLIST, I),
          list(MODEL = code$model, INSTRLIST = as.name(instrListName), I = code$nodes[[3]])
        )
      } else {
        newRunCode <- substitute(
          model_values_nodes_(MODEL, INSTRLIST),
          list(MODEL = code$model, INSTRLIST = as.name(instrListName))
        )
      }
      return(newRunCode)
    }

    accessArgList <- list(source = code$model, nodes = code$nodes, logProb = FALSE, logProbOnly = FALSE)

    useAccessorVectorByIndex <- FALSE
    if (hasBracket(accessArgList$nodes)) {
      useAccessorVectorByIndex <- TRUE
      if (length(accessArgList$nodes) != 3) stop(paste0("Problem with ", deparse(code), ". If you need to index on the nodes argument there should be only one index."))
      nodesIndexExpr <- accessArgList$nodes[[3]]
      accessArgList$nodes <- accessArgList$nodes[[2]]
    }
    # Unindexed scalar mode is the same as raw mode: all the values, flattened.

    multiCopierNames <- multiCopier_setupCodeTemplate$makeSetupNames(accessArgList)
    # fields <- multiCopier_setupCodeTemplate$makeFields(accessArgList)
    addNecessarySetupAndInitCode(
      multiCopier_setupCodeTemplate,
      accessArgList, nfProc
    )
    if (!useAccessorVectorByIndex) {
      newRunCode <- substitute(
        getOrSetValues_(MCN), # at the time of this writing, nCompiler's custom opDef support won't handle what we'd need for MCN$getOrSetValues().
        list(MCN = as.name(multiCopierNames[1]))
      )
    } else {
      # The multiCopier is the same one as for values(model, nodes), with one view per entry of nodes.
      newRunCode <- substitute(
        getOrSetValues_indexed_(MCN, I, MODE),
        list(MCN = as.name(multiCopierNames[1]), I = nodesIndexExpr, MODE = mode)
      )
    }
    return(newRunCode)
  }
)

nimCopy_keywordInfo <- keywordInfoClass(
  keyword = "nimCopy",
  processor = function(code, nfProc, RCfunProc) {
    if (is.null(nfProc)) stop("Can\'t call copy (nimCopy) from a nimbleFunction without setup code")
    # possibleObjects <- c("symbolModel", "symbolModelValues", "symbolModelVariableAccessorVector", "symbolModelValuesAccessorVector")
    # modelValuesTypes <- c("symbolModelValues", "symbolModelValuesAccessorVector")
    possibleObjects <- c("symbolModel", "symbolModelValues")
    modelValuesTypes <- c("symbolModelValues")
    accessTypes <- c("symbolModelVariableAccessorVector", "symbolModelValuesAccessorVector")
    logProb <- if (is.null(code$logProb)) FALSE else code$logProb
    logProbOnly <- if (is.null(code$logProbOnly)) FALSE else code$logProbOnly
    from_ArgList <- list(
      name = code$from, source = code$from, class = symTypeFromSymTab(code$from, nfProc$setupSymTab, options = possibleObjects),
      row = code$row, nodes = code$nodes, sourceType = NA, logProb = logProb, logProbOnly = logProbOnly
    )
    to_ArgList <- list(
      name = code$to, source = code$to, class = symTypeFromSymTab(code$to, nfProc$setupSymTab, options = possibleObjects),
      row = code$rowTo, nodes = code$nodesTo, sourceType = NA, logProb = logProb, logProbOnly = logProbOnly
    )
    if (is.null(from_ArgList$class)) {
      stop("Error in nimCopy: '", code$from, "' is not a recognized model or modelValues object.")
    }
    if (is.null(to_ArgList$class)) {
      stop("Error in nimCopy: '", code$to, "' is not a recognized model or modelValues object.")
    }
    if (from_ArgList$class %in% modelValuesTypes) {
      if (isCodeArgBlank(code, "row")) stop("row argument missing in copy call")
      # from_ArgList$row <- code$row
    }
    if (to_ArgList$class %in% modelValuesTypes) {
      if (isCodeArgBlank(code, "rowTo")) {
        if (isCodeArgBlank(code, "row")) {
          stop("row argument missing in copy call")
        } else {
          to_ArgList$row <- code$row
        }
      } # else {
      # to_ArgList$row <- code$rowTo
      # }
    }
    # For a modelValues side, the model side (if any) is used to find logProb elements of nodes.
    logProbModel <- if (from_ArgList$class == "symbolModel") code$from else if (to_ArgList$class == "symbolModel") code$to else NULL
    from_ArgList$model <- to_ArgList$model <- logProbModel
    if (isCodeArgBlank(code, "nodes")) {
      # No nodes means all variables of from (including or only logProb variables, per
      # logProb and logProbOnly), which then need no logProb expansion. See nimbleModel's nimCopy.R.
      from_ArgList$nodes <- substitute(
        nimbleModel::nimCopy_allVars(FROM, LOGPROB, LOGPROBONLY),
        list(FROM = code$from, LOGPROB = logProb, LOGPROBONLY = logProbOnly)
      )
      from_ArgList$logProb <- from_ArgList$logProbOnly <- FALSE
      # For the setup names (instead of the deparsed call).
      from_ArgList$nodesTag <- paste("allVars_LP", deparse(logProb), "LPO", deparse(logProbOnly), sep = "_")
    }
    if (isCodeArgBlank(code, "nodesTo")) {
      # The same nodes, already expanded or not in the same way.
      to_ArgList$nodes <- from_ArgList$nodes
      to_ArgList$logProb <- from_ArgList$logProb
      to_ArgList$logProbOnly <- from_ArgList$logProbOnly
      to_ArgList$nodesTag <- from_ArgList$nodesTag
    }

    # Copying within one object (e.g. between rows of a modelValues) needs separate
    # from and to multiCopiers, since each holds its own active row.
    if (identical(code$from, code$to)) to_ArgList$roleTag <- "to"

    from_ArgList$sourceType <- if (from_ArgList$class == "symbolModel") "model" else "modelValues"
    to_ArgList$sourceType <- if (to_ArgList$class == "symbolModel") "model" else "modelValues"

    fromMultiCopierNames <- multiCopier_setupCodeTemplate$makeSetupNames(from_ArgList)
    # fields <- multiCopier_setupCodeTemplate$makeFields(accessArgList)
    addNecessarySetupAndInitCode(
      multiCopier_setupCodeTemplate,
      from_ArgList, nfProc
    )
    toMultiCopierNames <- multiCopier_setupCodeTemplate$makeSetupNames(to_ArgList)
    # fields <- multiCopier_setupCodeTemplate$makeFields(accessArgList)
    addNecessarySetupAndInitCode(
      multiCopier_setupCodeTemplate,
      to_ArgList, nfProc
    )

    runCode <- substitute(
      nimCopy_(from = FROM, fromRow = (FR) - 1, to = TO, toRow = (TR) - 1),
      list(
        # A model side has no row (it is ignored), so use 1 in case row or rowTo is blank.
        FROM = as.name(fromMultiCopierNames[1]), FR = if (from_ArgList$sourceType == "model") 1 else from_ArgList$row,
        TO = as.name(toMultiCopierNames[1]), TR = if (to_ArgList$sourceType == "model") 1 else to_ArgList$row
      )
    )

    # if (from_ArgList$class == "symbolModel") {
    #   isMVfrom <- 0
    #   accessFrom_ArgList <- list(model = code$from, nodes = from_ArgList$nodes, logProb = code$logProb, logProbOnly = code$logProbOnly)
    #   accessFrom_name <- modelVariableAccessorVector_setupCodeTemplate$makeName(accessFrom_ArgList)
    #   addNecessarySetupCode(accessFrom_name, accessFrom_ArgList, modelVariableAccessorVector_setupCodeTemplate, nfProc)
    # } else if (from_ArgList$class == "symbolModelValues") {
    #   isMVfrom <- 1
    #   accessFrom_ArgList <- list(modelValues = code$from, nodes = from_ArgList$nodes, logProb = code$logProb, logProbOnly = code$logProbOnly, row = from_ArgList$row)
    #   accessFrom_name <- modelValuesAccessorVector_setupCodeTemplate$makeName(accessFrom_ArgList)
    #   addNecessarySetupCode(accessFrom_name, accessFrom_ArgList, modelValuesAccessorVector_setupCodeTemplate, nfProc)
    # } else if (from_ArgList$class %in% accessTypes) {
    #   isMVfrom <- as.integer(from_ArgList$class == "symbolModelValuesAccessorVector")
    #   accessFrom_name <- as.character(code$from)
    # }

    # if (to_ArgList$class == "symbolModel") {
    #   isMVto <- 0
    #   accessTo_ArgList <- list(model = code$to, nodes = to_ArgList$nodes, logProb = code$logProb, logProbOnly = code$logProbOnly)
    #   accessTo_name <- modelVariableAccessorVector_setupCodeTemplate$makeName(accessTo_ArgList)
    #   addNecessarySetupCode(accessTo_name, accessTo_ArgList, modelVariableAccessorVector_setupCodeTemplate, nfProc)
    # } else if (to_ArgList$class == "symbolModelValues") {
    #   isMVto <- 1
    #   accessTo_ArgList <- list(modelValues = code$to, nodes = to_ArgList$nodes, logProb = code$logProb, logProbOnly = code$logProbOnly, row = to_ArgList$row)
    #   accessTo_name <- modelValuesAccessorVector_setupCodeTemplate$makeName(accessTo_ArgList)
    #   addNecessarySetupCode(accessTo_name, accessTo_ArgList, modelValuesAccessorVector_setupCodeTemplate, nfProc)
    # } else if (to_ArgList$class %in% accessTypes) {
    #   isMVto <- as.integer(to_ArgList$class == "symbolModelValuesAccessorVector")
    #   accessTo_name <- as.character(code$to)
    # }
    # if (getNimbleOption("useNewNimCopy")) {
    #   copierVector_ArgList <- list(accessFrom_name = accessFrom_name, accessTo_name = accessTo_name, isMVto = isMVto, isMVfrom = isMVfrom)
    #   copierVector_name <- copierVector_setupCodeTemplate$makeName(copierVector_ArgList)
    #   addNecessarySetupCode(copierVector_name, copierVector_ArgList, copierVector_setupCodeTemplate, nfProc)
    # }

    # if (!getNimbleOption("useNewNimCopy")) {
    #   ## What happens below is a bit convoluted and really for backwards compatibility
    #   runCode <- substitute(
    #     nimCopy(from = FROM_ACCESS, rowFrom = NA, to = TO_ACCESS, rowTo = NA),
    #     list(FROM_ACCESS = as.name(accessFrom_name), TO_ACCESS = as.name(accessTo_name))
    #   )
    #   if (from_ArgList$class %in% modelValuesTypes) {
    #     runCode$rowFrom <- from_ArgList$row
    #   }
    #   if (to_ArgList$class %in% modelValuesTypes) {
    #     runCode$rowTo <- to_ArgList$row
    #   }
    # } else {
    #   rowFromArg <- if (from_ArgList$class %in% modelValuesTypes) from_ArgList$row else NA
    #   rowToArg <- if (to_ArgList$class %in% modelValuesTypes) {
    #     if (identical(rowFromArg, NA)) {
    #       rowFromArg <- 0
    #       unusedArg <- NA
    #     } else {
    #       unusedArg <- 0
    #     }
    #     to_ArgList$row
    #   } else {
    #     unusedArg <- NA
    #     NA
    #   }
    #   runCode <- substitute(
    #     nimCopy(copierVector = COPIER_VECTOR, rowFrom = ROWFROM, rowTo = ROWTO, unused = UNUSED),
    #     list(
    #       COPIER_VECTOR = as.name(copierVector_name),
    #       ROWFROM = rowFromArg, ROWTO = rowToArg, UNUSED = unusedArg
    #     )
    #   )
    # }
    # runCode <- runCode[as.character(runCode) != "NA"]
    return(runCode)
  }
)

doubleBracket_keywordInfo <- keywordInfoClass(
  keyword = "[[",
  processor = function(code, nfProc, RCfunProc) {
    callerCode <- code[[2]]
    if (is.null(nfProc)) stop("No allowed use of [[ in a nimbleFunction without setup code.")
    possibleObjects <- c("symbolModel", "symbolNimPtrList", "symbolNimbleFunctionList", "symbolNimbleList")
    class <- symTypeFromSymTab(code[[2]], nfProc$setupSymTab, options = possibleObjects)
    if (is.null(class)) { ## assume that an element of a run-time provided nimbleList is being accessed
      # Example of how we used to end up here:
      # getParam created code with somename_instrList[[1]],
      # then we are here for the `[[` but the somename_instrList is not in the symbol table yet.
      # (getParam and getBound now use model_getParam_indexed / model_getBound_indexed at step 1 instead.)
      return(code)
      # In nimble, we got here by a nimbleList case.
      # message("Keyword processor for [[ hasn't handled this case (class is null)")
      # nl_charName <- as.character(callerCode)
      # nl_fieldName <- as.character(code[[3]])
      # newRunCode <- substitute(nfVar(NIMBLELIST, VARNAME), list(NIMBLELIST = as.name(nl_charName), VARNAME = nl_fieldName))
      # return(newRunCode)
    }
    if (class == "symbolNimPtrList" || class == "symbolNimbleFunctionList") {
      return(code)
    }
    if (class == "symbolNimbleList") {
      # # 	Code is of the form
      # #  myNimbleList[['myVar']]
      # nl_charName <- as.character(callerCode)
      # nl_fieldName <- as.character(code[[3]])
      # newRunCode <- substitute(nfVar(NIMBLELIST, VARNAME), list(NIMBLELIST = as.name(nl_charName), VARNAME = nl_fieldName))
      # return(newRunCode)
      return(code)
    }
    if (class == "symbolModel") {
      singleAccess_ArgList <- list(code = code, model = code[[2]], nodeExpr = code[[3]])
      nodeArg <- code[[3]]
      dbArgs <- modelDoubleBracketArgs(code)
      if (is.null(dbArgs$as) && isTRUE(dbArgs$flex)) {
        # model[[v, flex = TRUE]]: pass through to nCompiler's obj[[name]], which looks up
        # the whole variable by name at run time and returns an ETaccessor
        # (typically used inside nAs). Nothing is precomputed, so v is a run-time value.
        # v must be a variable name; indexing is not allowed in this case.
        checkFlexPassThroughNode(nodeArg, code, nfProc)
        return(code[1:3])
      }
      if (!is.null(dbArgs$as)) {
        # model[[v, as = T]]: the type comes from T, not from the instances, and
        # v is matched to it by flex rules (e.g. vector as matrix, row- or col-matrix as vector).
        if (is.character(nodeArg)) {
          singleAccess_ArgList$nodeIsLiteral <- TRUE
          if (length(nodeArg) != 1) {
            stop(paste0("Problem in ", deparse(code), ". ", deparse(nodeArg), " must have exactly one element."),
              call. = FALSE
            )
          }
        } else if (!is.name(nodeArg)) {
          stop("In ", deparse(code), ": the variable or node must be a string or a setup variable, ",
            "not an expression such as `nodes[i]`. For the latter case use `values()` instead.",
            call. = FALSE
          )
        }
        nDim <- modelDoubleBracketAsNDim(dbArgs$as, code)
        singleAccess_ArgList$flex <- TRUE
        useMap <- nDim > 0
      } else if (is.character(nodeArg)) {
        singleAccess_ArgList$nodeIsLiteral <- TRUE
        # nodeArg is hard-coded, not a variable.
        if (length(nodeArg) != 1) {
          stop(
            paste0(
              "Problem in ",
              deparse(code), ". ",
              deparse(nodeArg),
              " must have exactly one element."
            ),
            call. = FALSE
          )
        }
        allNDims <- lapply(nfProc$instances, function(x) {
          model <- eval(singleAccess_ArgList$model,
            envir = x
          )
          nimbleModel::getVarIndsInfo(nodeArg, model)$nDim
        })

        if (length(unique(allNDims)) > 1) {
          stop(
            paste0(
              "Error for ", deparse(code),
              ". Inconsistent numbers of dimensions for different instances."
            ),
            call. = FALSE
          )
        }
        nDim <- allNDims[[1]]
        useMap <- nDim > 0

        ## ##
        ## ## If input is of the form model[['a']]
        ## ## and a is non-scalar,
        ## ## we treat it like model$a, which handles either
        ## In nimble we could do this.
        ## In nimble2 we access models via base class,
        ## so we don't rely on direct access to named variables.
        ## and instead we go through the regular machinery
        ## with an adapation for a literal node arg
        # if (useMap & length(varAndIndices$indices) == 0) {
        #   return(
        #     keywordList[["$"]]$processor(code, nfProc, RCfunProc)
        #   )
        # }

        ## ## Following line adds up 0 for each scalar index
        ## ## and 1 for each non-scalar index to determine if the
        ## ## accessed node is scalar
        ## nDim <- sum(1 - unlist(lapply(varAndIndices$indices, is.numeric) ) )
        ## useMap <- nDim > 0
      } else {
        allNDims <- determineNdimsFromNfproc(singleAccess_ArgList$model, nodeArg, nfProc)
        if (length(unique(allNDims)) > 1) {
          stop(
            paste0(
              "Error for ", deparse(code),
              ". Inconsistent numbers of dimensions for different instances."
            ),
            call. = FALSE
          )
        }
        nDim <- allNDims[[1]]
        useMap <- nDim > 0
      }
      if (useMap) {
        singleAccess_ArgList$nDim <- nDim
        fields <- map_SetupTemplate$makeFields(singleAccess_ArgList)
        addNecessarySetupAndInitCode(map_SetupTemplate, singleAccess_ArgList, nfProc)
        ans <- as.name(names(fields)[1])
      } else {
        newFields <- singleModelIndexAccess_SetupTemplate$makeFields(singleAccess_ArgList)
        accessName <- names(newFields)[1]
        addNecessarySetupAndInitCode(singleModelIndexAccess_SetupTemplate, singleAccess_ArgList, nfProc)
        # ans <- substitute(ACCESSNAME[MFLATINDEX], list(ACCESSNAME = as.name(accessName), MFLATINDEX = as.name(paste0(accessName, '_flatIndex'))))
        ans <- substitute(ACCESSNAME[1], list(ACCESSNAME = as.name(accessName))) # The index will become "1 - 1".
        # ans <- makeSingleIndexAccessExpr(accessName, as.name(accessName))
      }
      return(ans)
    }
    stop("Incorrect use of double brackets in: '", deparse(code), "'.")
  }
)

modelMemberFun_keywordInfo <- keywordInfoClass(
  keyword = "multiple",
  processor = function(code, nfProc, RCfunProc) {
    ## if we get here it must be model$member(args)
    ## We will turn it into member(model, args)
    newRunCode <- do.call("call",
      c(
        list(
          as.character(code[[1]][[3]]),
          code[[1]][[2]]
        ),
        as.list(code[-1])
      ),
      quote = TRUE
    )
    return(newRunCode)
  }
)

dollarSign_keywordInfo <- keywordInfoClass(
  keyword = "$",
  processor = function(code, nfProc, RCfunProc) {
    callerCode <- code[[2]]
    if (is.null(nfProc)) {
      cat("caught a case where dollarSign keyword processor is called without nfProc.\n")
      browser()
      #   nl_fieldName <- as.character(code[[3]])
      #   newRunCode <- substitute(nfVar(NIMBLELIST, VARNAME), list(NIMBLELIST = callerCode, VARNAME = nl_fieldName))
      #   return(newRunCode)
    }

    doubleBracketCase <- FALSE
    if (length(callerCode) > 1) {
      if (deparse(callerCode[[1]] == "[[")) {
        doubleBracketCase <- TRUE
        symObj <- getSymObj_recurse(callerCode[[2]], nfProc$setupSymTab)
      }
    }
    if (!doubleBracketCase) {
      symObj <- getSymObj_recurse(callerCode, nfProc$setupSymTab)
    }

    class <- class(symObj)[1] ## symObj is allowed to be NULL

    # 	This extracts myNimbleFunction from the expression myNimbleFunction$foo()
    if (length(callerCode) > 1) {
      if (callerCode[[1]] == "$") { ## nested NL or NF case
        callerCode <- processKeyword(callerCode, nfProc, RCfunProc)
      }
    }
    #       This extracts myNimbleFunctionList from the expression myNimbleFunctionList[[i]]
    #       May be a better way to do this


    if (is.null(class) || class == "NULL") { ## assume that an element of a run-time provided nimbleList is being accessed
      #   nl_fieldName <- as.character(code[[3]])
      #   newRunCode <- substitute(nfVar(NIMBLELIST, VARNAME), list(NIMBLELIST = callerCode, VARNAME = nl_fieldName))
      #   return(newRunCode)
      return(code)
    }
    # }
    if (class == "symbolNimbleFunctionList") {
      #   nf_fieldName <- as.character(code[[3]])
      #   newRunCode <- substitute(nfMethod(NIMBLEFXN, METHODNAME), list(NIMBLEFXN = callerCode, METHODNAME = nf_fieldName))
      #   return(newRunCode)
      return(code)
    }
    if (class == "symbolModel") {
      singleAccess_ArgList <-
        list(code = code, model = callerCode, var = as.character(code[[3]]))
      # accessName <-
      #  singleVarAccess_SetupTemplate$makeName(singleAccess_ArgList)
      fields <-
        singleVarAccess_SetupTemplate$makeFields(singleAccess_ArgList)
      addNecessarySetupAndInitCode(
        singleVarAccess_SetupTemplate,
        singleAccess_ArgList, nfProc
      )
      model_obj <- eval(singleAccess_ArgList$model,
        envir = nfProc$instances[[1]]
      )
      varInfo <- model_obj$modelDef$varInfo[[singleAccess_ArgList$var]]
      nDim <- varInfo$nDim
      if (length(nDim) == 0 || is.na(nDim)) {
        cat("Problem: nDim is invalid for keyword processing of model$var\n")
        browser()
      }
      # In nimble we also used size, but that may not be necessary
      if (nDim == 0) {
        nDim <- 1
      } ## There is no such thing as a scalar in a model
      as_type <- paste0("double(", nDim, ")")
      newRunCode <- substitute(
        nAs(FIELDNAME, ASTYPE),
        list(FIELDNAME = as.name(names(fields)[1]), ASTYPE = as_type)
      )
      return(newRunCode)
    }
    if (class == "symbolNimbleFunction") {
      # 	Code is of the form myNimbleFunction$myMethod
      #   or myNimbleFunction$myVar


      # 	Note that we have cut off '()' in the case of myMethod, so we must inspect the
      #   nested symbol for myMethod to determine whether it is a method or variable
      code[[2]] <- callerCode
      return(code)

      # nf_fieldName <- as.character(code[[3]])
      # objectSymbol <- symObj$nfProc$setupSymTab$getSymbolObject(nf_fieldName)
      # if (class(objectSymbol)[[1]] == "symbolMemberFunction") {
      #   newRunCode <- substitute(nfMethod(NIMBLEFXN, METHODNAME), list(NIMBLEFXN = callerCode, METHODNAME = nf_fieldName))
      #   return(newRunCode)
      # } else {
      #   # We *assume* that if its not a member function, it should be treated with
      #   # nfVar
      #   newRunCode <- substitute(nfVar(NIMBLEFXN, VARNAME), list(NIMBLEFXN = callerCode, VARNAME = nf_fieldName))
      #   return(newRunCode)
      # }
    }
    if (class == "symbolNimbleList") {
      #   # 	Code is of the form
      #   #  myNimbleList$myVar
      #   nl_fieldName <- as.character(code[[3]])
      #   newRunCode <- substitute(nfVar(NIMBLELIST, VARNAME), list(NIMBLELIST = callerCode, VARNAME = nl_fieldName))
      #   return(newRunCode)
      return(code)
    }
    # if (class == "symbolNimbleFunctionList") {
    #   # 	Code is of the form myNimbleFunctionList[[i]]$foo	(foo should be a method)
    #   # 	At this point, we cannot access variables of a nimble function list, ie
    #   # 	myNimbleFunctionList[[i]]$myVariable is not allowed
    #   # 	If we add this functionality, we will need to look up what foo as we do
    #   # 	for the nimbleFunction case above

    #   nf_name <- code[[2]]
    #   nf_fieldName <- as.character(code[[3]])
    #   newRunCode <- substitute(nfMethod(NIMBLEFXN, METHODNAME), list(NIMBLEFXN = nf_name, METHODNAME = nf_fieldName))
    #   return(newRunCode)
    # }
  }
)

singleBracket_keywordInfo <- keywordInfoClass(
  keyword = "[",
  processor = function(code, nfProc, RCfunProc) {
    if (is.null(nfProc)) {
      return(code)
    }
    class <- symTypeFromSymTab(code[[2]], nfProc$setupSymTab)
    if (class == "symbolModelValues") {
      if (length(code) < 4) {
        stop(paste0("incorrect syntax for accessing element of modelValues: ", deparse(code)))
      }
      singleMVAccess_ArgList <- list(code = code, modelValues = code[[2]], var = code[[3]], row = code[[4]])
      fields <- singleModelValuesAccessor_SetupTemplate$makeFields(singleMVAccess_ArgList)
      addNecessarySetupAndInitCode(singleModelValuesAccessor_SetupTemplate, singleMVAccess_ArgList, nfProc)
      if (length(code) == 4) {
        indexExpr <- code[[4]]
      } else {
        indexExpr <- substitute(1)
      }
      # need to find nDim
      nList_name <- names(fields)[1]
      # Next steps with instances could be separated and generalized.
      varName <- if (is.character(code[[3]])) {
        code[[3]]
      } else {
        nfProc$intances[[1]][[as.character(code[[3]])]]
      }
      nDim <- nfProc$instances[[1]][[as.character(code[[2]])]]$varInfo$vars[[varName]]$nDim
      literal_part <- paste0(nList_name, "->access_at((", indexExpr, ")-1)")
      # cppCode <- paste0("nAs(", nList_name, "->access_at(", indexExpr, "), double(", nDim, "))")
      return(substitute(
        nAs(nCpp(LITERAL), double(NDIM)),
        list(
          LITERAL = literal_part,
          NDIM = nDim
        )
      ))
    }
    return(code)
  }
)

length_char_keywordInfo <- keywordInfoClass(
  keyword = "length",
  processor = function(code, nfProc, RCfunProc) {
    if (is.null(nfProc)) {
      return(code)
    }
    if (length(code) < 2) stop("length() used without an argument")
    class <- symTypeFromSymTab(code[[2]], nfProc$setupSymTab)
    if (class == "symbolString") {
      length_char_ArgList <- list(code = code, string = code[[2]])
      accessName <- length_char_SetupTemplate$makeName(length_char_ArgList)
      addNecessarySetupCode(accessName, length_char_ArgList, length_char_SetupTemplate, nfProc)
      return(substitute(LENGTHNAME, list(LENGTHNAME = as.name(accessName))))
    }
    return(code)
  }
)

nimIntegrate_keywordInfo <- keywordInfoClass(
  keyword = "nimIntegrate",
  processor = function(code, nfProc, RCfunProc) {
    if (code$abs.tol == quote(rel.tol)) {
      code$abs.tol <- code$rel.tol
    }
    iTols <- which(names(code) %in% c("rel.tol", "abs.tol"))
    for (i in iTols) {
      code_i <- code[[i]]
      if (length(code_i) > 1) {
        if (".Machine" %in% all.vars(code_i)) { # Must be an expression using .Machine$double.eps or related
          code[[i]] <- eval(code_i)
        }
      }
    }
    code
  }
)

nimDerivs_keywordInfo <- keywordInfoClass(
  keyword = "nimDerivs",
  processor = function(code, nfProc, RCfunProc) {
    wrtArgs <- code[["wrt"]]
    ## First check to see if nimFxn argument is a method.
    fxnCall <- code[[2]][[1]]
    order <- code[["order"]]
    outInds <- code[["outInds"]]
    inDir <- code[["inDir"]]
    outDir <- code[["outDir"]]

    calculateCase <- FALSE
    if (deparse(fxnCall) == "calculate") {
      calculateCase <- TRUE
    } else if (length(fxnCall) == 3 &&
      (deparse(fxnCall[[1]]) == "$" &&
        deparse(fxnCall[[3]]) == "calculate")) {
      ## re-arrange nimDerivs(model$calculate(...), ...) to nimDerivs(calculate(model, ...), ...)
      code[[2]] <- modelMemberFun_keywordInfo$processor(code[[2]], nfProc)
      code[[2]] <- matchKeywordCode(code[[2]], nfProc)
      calculateCase <- TRUE
    }
    non_NA_arg <- function(arg) {
      if (is.call(arg)) {
        return(TRUE)
      }
      if (is.name(arg)) {
        return(TRUE)
      }
      !isTRUE(all(is.na(arg)))
    }
    if (calculateCase) {
      if (non_NA_arg(outInds) || non_NA_arg(inDir) || non_NA_arg(outDir)) {
        warning("nimDerivs with calculate() does not support outInds, inDir, or outDir arguments. They will be ignored.")
      }
      innerCode <- code[[2]]
      if (length(code$wrt) == 1) {
        if (!is.name(code$wrt)) {
          if (is.na(code$wrt[1])) {
            stop("Derivatives of a call to 'calculate()' must have 'wrt' argument specified.")
          }
        }
      }
      innerCode$wrt <- code$wrt
      newCode <- calculate_keywordInfo$processor(innerCode, nfProc, RCfunProc)
      newCode[[1]] <- as.name("nimDerivs_calculate")
      newCode$orderVector <- code$order
      newCode$update <- if (is.null(code[["update"]])) TRUE else code[["update"]]
      newCode$reset <- if (is.null(code[["reset"]])) FALSE else code[["reset"]]
      return(newCode)
    }
    ## Not a calculate case:
    if (!is.null(nfProc$origMethods[[deparse(fxnCall)]])) {
      derivMethod <- nfProc$origMethods[[deparse(fxnCall)]]
      derivMethodArgs <- derivMethod$getArgInfo()

      ## Only make the wrt substitution if the names are baked in as character
      wrtArg <- code$wrt

      # For extending to outInds, inDir, and outDir, we will
      # 1. Give warnings if either wrt and inDir are given
      #   or outInds and outDir are given.
      #   Treat wrt and outInds as over-riding the others.
      # 2. I think we can leave the rest as is, except set NAs to -1s for an easier flag inside C++.
      #    wrt gets more handling here, resulting in default (-1, -1) if wrt is NULL.
      #    But sizeProcessing with do makeVectorIfNeeded so the others can be left as is.

      ## We thought about some argument warnings here, but any warnings need to be run-time.
      ## wrt and inDir don't make sense in one call, but they can both be run-time so can change betwen calls.
      ## outDir and outInds are similar and are even both allowed because in the (run-time) case or order=2
      ## the outInds are used for the Jacobian and the outDir for the Hessian reverse.
      for (nameToCheck in c("outInds")) { ## Oops, general loop but only one case.
        if (!non_NA_arg(code[[nameToCheck]])) {
          code[[nameToCheck]] <- substitute(A, list(A = -1))
        } # get -1 as a number, not parse tree of -(1)
      }
      for (nameToCheck in c("inDir", "outDir")) {
        if (!non_NA_arg(code[[nameToCheck]])) {
          code[[nameToCheck]] <- as.numeric(NA)
        } # ensure it is a numeric NA.
      }

      doPreprocess <- FALSE
      if (is.numeric(wrtArg) | is.logical(wrtArg)) {
        if (any(is.na(wrtArg[1]))) { ## wrt = NULL (default), set to NA, which will become -1 by convertWrtArgToIndices and then c(-1, -1) in the setup code
          doPreprocess <- TRUE
        }
      } else if (is.name(wrtArg)) { ## wrt = some_index_var_maybe_from_setup
        ## do nothing
      } else if (deparse(wrtArg[[1]]) == "nimC") { ## wrt = c('x', ...)
        if (is.character(wrtArg[[2]])) {
          doPreprocess <- TRUE
        }
      } else if (is.character(wrtArg)) { ## wrt = 'x'
        doPreprocess <- TRUE
      } ## In any other setting, it must be an index vector and we leave it alone here.
      ##
      if (doPreprocess) {
        wrt_argList <- list(
          fxnCall = fxnCall,
          wrt = code$wrt,
          #                   vector = wrtArgIndices
          derivMethodArgs = derivMethodArgs
        )
        accessName <- wrtVector_setupCodeTemplate$makeName(wrt_argList)
        addNecessarySetupCode(accessName, wrt_argList, wrtVector_setupCodeTemplate, nfProc)
        code[["wrt"]] <- substitute(
          VECNAME,
          list(VECNAME = as.name(accessName))
        )
      }
      ## Check if model and updateNodes are provided.
      ## If so, create a nodeFxnVector for them.
      modelProvided <- is.name(code[["model"]])
      updateNodesProvided <- is.name(code[["updateNodes"]])
      if (!updateNodesProvided) {
        if (is.character(code[["updateNodes"]])) {
          updateNodesProvided <- !is.na(code[["updateNodes"]][1])
        }
      }
      constantNodesProvided <- is.name(code[["constantNodes"]])
      if (!constantNodesProvided) {
        if (is.character(code[["constantNodes"]])) {
          constantNodesProvided <- !is.na(code[["constantNodes"]][1])
        }
      }
      if (xor(modelProvided, updateNodesProvided || constantNodesProvided)) {
        stop("nimDerivs arguments model and at least one of updateNodes or constantNodes must be provided together or not at all.")
      }
      if (modelProvided) { ## At this point that means both were provided
        DMUNargList <- list(
          model = code$model,
          updateNodes = if (updateNodesProvided) code[["updateNodes"]] else NULL,
          constantNodes = if (constantNodesProvided) code[["constantNodes"]] else NULL
        )
        accessName <- nodeFunctionVector_DerivsModelUpdateNodes_SetupTemplate$makeName(DMUNargList)
        addNecessarySetupCode(accessName, DMUNargList, nodeFunctionVector_DerivsModelUpdateNodes_SetupTemplate, nfProc)
        ## code[['model']] <- NULL
        ## if(updateNodesProvided) code[['updateNodes']] <- NULL
        ## if(constantNodesProvided) code[['constantNodes']] <- NULL
        code[["updateNodesName"]] <- accessName
      }
      code[["model"]] <- NULL
      code[["updateNodes"]] <- NULL
      code[["constantNodes"]] <- NULL
    }
    return(code)
  }
)

derivInfo_keywordInfo <- keywordInfoClass(
  keyword = "derivInfo",
  processor = function(code, nfProc, RCfunProc) {
    fxnCall <- code[[2]][[1]]
    calculateCase <- FALSE
    if (deparse(fxnCall) == "calculate") {
      calculateCase <- TRUE
    } else if (length(fxnCall) == 3 &&
      (deparse(fxnCall[[1]]) == "$" &&
        deparse(fxnCall[[3]]) == "calculate")) {
      ## re-arrange nimDerivs(model$calculate(...), ...) to nimDerivs(calculate(model, ...), ...)
      code[[2]] <- modelMemberFun_keywordInfo$processor(code[[2]], nfProc)
      code[[2]] <- matchKeywordCode(code[[2]], nfProc)
      calculateCase <- TRUE
    }
    if (!calculateCase) {
      stop("The first argument to derivInfo must be a call to calculate(model, ...) or model$calculate(...)")
    }
    innerCode <- code[[2]]
    if (is.null(code$wrt)) {
      stop("derivInfo must provide 'wrt' argument.")
    }
    innerCode$wrt <- code$wrt
    newCode <- calculate_keywordInfo$processor(innerCode, nfProc, RCfunProc)
    return(newCode)
  }
)

# 	KeywordList
keywordList <- new.env()
keywordList[["nimSeq"]] <- nimSeq_keywordInfo
keywordList[["getParam"]] <- getParam_keywordInfo
keywordList[["getBound"]] <- getBound_keywordInfo
keywordList[["values"]] <- values_keywordInfo
keywordList[["calculate"]] <- calculate_keywordInfo
keywordList[["calculateDiff"]] <- calculateDiff_keywordInfo
keywordList[["simulate"]] <- simulate_keywordInfo
keywordList[["getLogProb"]] <- getLogProb_keywordInfo
keywordList[["nimCopy"]] <- nimCopy_keywordInfo
keywordList[["[["]] <- doubleBracket_keywordInfo
keywordList[["$"]] <- dollarSign_keywordInfo
keywordList[["["]] <- singleBracket_keywordInfo
keywordList[["besselK"]] <- besselK_keywordInfo
keywordList[["dgamma"]] <- d_gamma_keywordInfo
keywordList[["pgamma"]] <- pq_gamma_keywordInfo
keywordList[["qgamma"]] <- pq_gamma_keywordInfo
keywordList[["rgamma"]] <- rgamma_keywordInfo
keywordList[["dinvgamma"]] <- d_gamma_keywordInfo
keywordList[["pinvgamma"]] <- pq_gamma_keywordInfo
keywordList[["qinvgamma"]] <- pq_gamma_keywordInfo
keywordList[["rinvgamma"]] <- rgamma_keywordInfo
keywordList[["dsqrtinvgamma"]] <- d_gamma_keywordInfo
keywordList[["psqrtinvgamma"]] <- pq_gamma_keywordInfo
keywordList[["qsqrtinvgamma"]] <- pq_gamma_keywordInfo
keywordList[["rsqrtinvgamma"]] <- rgamma_keywordInfo
keywordList[["ddexp"]] <- d_gamma_keywordInfo
keywordList[["pdexp"]] <- pq_gamma_keywordInfo
keywordList[["qdexp"]] <- pq_gamma_keywordInfo
keywordList[["rdexp"]] <- rgamma_keywordInfo
# can be handled the same as gamma, so include although we have dexp_nimble too
keywordList[["dexp"]] <- d_gamma_keywordInfo
keywordList[["pexp"]] <- pq_gamma_keywordInfo
keywordList[["qexp"]] <- pq_gamma_keywordInfo
keywordList[["rexp"]] <- rgamma_keywordInfo

keywordList[["dexp_nimble"]] <- d_exp_nimble_keywordInfo
keywordList[["pexp_nimble"]] <- pq_exp_nimble_keywordInfo
keywordList[["qexp_nimble"]] <- pq_exp_nimble_keywordInfo
keywordList[["rexp_nimble"]] <- rexp_nimble_keywordInfo

keywordList[["length"]] <- length_char_keywordInfo ## active only if argument has type character

keywordList[["nimIntegrate"]] <- nimIntegrate_keywordInfo

keywordList[["nimDerivs"]] <- nimDerivs_keywordInfo
keywordList[["derivInfo"]] <- derivInfo_keywordInfo

keywordListModelMemberFuns <- new.env()
keywordListModelMemberFuns[["calculate"]] <- modelMemberFun_keywordInfo
keywordListModelMemberFuns[["simulate"]] <- modelMemberFun_keywordInfo
keywordListModelMemberFuns[["calculateDiff"]] <- modelMemberFun_keywordInfo
keywordListModelMemberFuns[["getLogProb"]] <- modelMemberFun_keywordInfo
keywordListModelMemberFuns[["getParam"]] <- modelMemberFun_keywordInfo
keywordListModelMemberFuns[["getBound"]] <- modelMemberFun_keywordInfo


matchFunctions <- new.env()
matchFunctions[["setSize"]] <- function(obj, ..., copy = TRUE, fillZeros = TRUE) {}
# matchFunctions[["nimC"]] <- nimC
matchFunctions[["nimRep"]] <- function(x, times = 1, length.out, each = 1) {}
# matchFunctions[["nimSeq"]] <- nimSeq
# matchFunctions[["nimNumeric"]] <- nimNumeric
# matchFunctions[["nimInteger"]] <- nimInteger
# matchFunctions[["nimLogical"]] <- nimLogical
# matchFunctions[["nimMatrix"]] <- nimMatrix
# matchFunctions[["nimArray"]] <- nimArray
matchFunctions[["values"]] <- function(model, nodes, accessor, mode) {}
matchFunctions[["getParam"]] <- function(model, node, param, nodeFunctionIndex, warn = TRUE) {}
matchFunctions[["getBound"]] <- function(model, node, bound, nodeFunctionIndex) {}
matchFunctions[["calculate"]] <- function(model, nodes, nodeFxnVector, nodeFunctionIndex) {}
matchFunctions[["calculateDiff"]] <- function(model, nodes, nodeFxnVector, nodeFunctionIndex) {}
matchFunctions[["simulate"]] <- function(model, nodes, includeData = FALSE, nodeFxnVector, nodeFunctionIndex) {}
matchFunctions[["getLogProb"]] <- function(model, nodes, nodeFxnVector, nodeFunctionIndex) {}
matchFunctions[["nimCopy"]] <- function(from, to, nodes, nodesTo, row, rowTo, logProb = FALSE, logProbOnly = FALSE) {}
matchFunctions[["double"]] <- function(nDim, dim, default, ...) {}
matchFunctions[["int"]] <- function(nDim, dim, default, ...) {}
# matchFunctions[["nimOptim"]] <- nimOptim
# matchFunctions[["nimIntegrate"]] <- nimIntegrate
# matchFunctions[["nimOptimDefaultControl"]] <- nimOptimDefaultControl
matchFunctions[["nimEigen"]] <- function(squareMat, symmetric = FALSE, only.values = FALSE) {}
matchFunctions[["nimSvd"]] <- function(mat, vectors = "full") {}
matchFunctions[["nimDerivs"]] <- function(call = NA,
                                          order = nimC(0, 1, 2),
                                          wrt = NA,
                                          model = NA, updateNodes = NA, constantNodes = NA,
                                          do_update = TRUE, reset = FALSE,
                                          outInds = NA, inDir = NA, outDir = NA) {}
# matchFunctions[["derivInfo"]] <- derivInfo
matchFunctions[["besselK"]] <- function(x, nu, expon.scaled = FALSE) {}
matchFunctions[["dgamma"]] <- function(x, shape, rate = 1, scale, log = FALSE) {}
matchFunctions[["rgamma"]] <- function(n, shape, rate = 1, scale) {}
matchFunctions[["qgamma"]] <- function(p, shape, rate = 1, scale, lower.tail = TRUE, log.p = FALSE) {}
matchFunctions[["pgamma"]] <- function(q, shape, rate = 1, scale, lower.tail = TRUE, log.p = FALSE) {}
matchFunctions[["dinvgamma"]] <- matchFunctions[["dsqrtinvgamma"]] <- function(x, shape, scale = 1, rate, log = FALSE) {}
matchFunctions[["rinvgamma"]] <- matchFunctions[["rsqrtinvgamma"]] <- function(n, shape, scale = 1, rate) {}
matchFunctions[["qinvgamma"]] <- matchFunctions[["qsqrtinvgamma"]] <- function(p, shape, scale = 1, rate, lower.tail = TRUE, log.p = FALSE) {}
matchFunctions[["pinvgamma"]] <- matchFunctions[["psqrtinvgamma"]] <- function(q, shape, scale = 1, rate, lower.tail = TRUE, log.p = FALSE) {}
matchFunctions[["dexp"]] <- function(x, rate = 1, log = FALSE) {}
matchFunctions[["rexp"]] <- function(n, rate = 1) {}
matchFunctions[["qexp"]] <- function(p, rate = 1, lower.tail = TRUE, log.p = FALSE) {}
matchFunctions[["pexp"]] <- function(q, rate = 1, lower.tail = TRUE, log.p = FALSE) {}
matchFunctions[["dexp_nimble"]] <- function(x, rate, scale = 1, log = FALSE) {}
matchFunctions[["rexp_nimble"]] <- function(n, rate, scale = 1) {}
matchFunctions[["qexp_nimble"]] <- function(p, rate, scale = 1, lower.tail = TRUE, log.p = FALSE) {}
matchFunctions[["pexp_nimble"]] <- function(q, rate, scale = 1, lower.tail = TRUE, log.p = FALSE) {}

matchFunctions[["ddexp"]] <- function(x, location, scale = 1, rate, log = FALSE) {}
matchFunctions[["rdexp"]] <- function(n, location, scale = 1, rate) {}
matchFunctions[["qdexp"]] <- function(p, location, scale = 1, rate, lower.tail = TRUE, log.p = FALSE) {}
matchFunctions[["pdexp"]] <- function(q, location, scale = 1, rate, lower.tail = TRUE, log.p = FALSE) {}

matchModelMemberFunctions <- new.env()
matchModelMemberFunctions[["calculate"]] <- function(nodes) {}
matchModelMemberFunctions[["calculateDiff"]] <- function(nodes) {}
matchModelMemberFunctions[["getLogProb"]] <- function(nodes) {}
matchModelMemberFunctions[["simulate"]] <- function(nodes, includeData = FALSE) {}
matchModelMemberFunctions[["getParam"]] <- function(node, param) {}
matchModelMemberFunctions[["getBound"]] <- function(node, bound) {}

# remove ncp from signatures
stripArgs <- function(fname, argNames) {
  if (exists(fname)) {
    args <- formals(eval(as.name(fname)))
    args <- args[-which(names(args) %in% argNames)]
    template <- function() {}
    formals(template) <- args
    return(template)
  } else {
    return(NULL)
  }
}

for (distfun in paste0(c("d", "p", "q", "r"), "beta")) {
  matchFunctions[[distfun]] <- stripArgs(distfun, "ncp")
}
for (distfun in paste0(c("d", "p", "q", "r"), "chisq")) {
  matchFunctions[[distfun]] <- stripArgs(distfun, "ncp")
}
for (distfun in paste0(c("d", "p", "q", "r"), "t")) {
  matchFunctions[[distfun]] <- stripArgs(distfun, "ncp")
}
for (distfun in paste0(c("d", "p", "q", "r"), "nbinom")) {
  matchFunctions[[distfun]] <- stripArgs(distfun, "mu")
}


# the following are standard in terms of both matchFunctions and keywordList
matchDistList <- list("binom", "cat", "dirch", "interval", "lnorm", "logis", "multi", "mnorm_chol", "mvt_chol", "norm", "pois", "t_nonstandard", "unif", "weibull", "wish_chol", "invwish_chol", "car_normal", "car_proper")

addDistList2matchFunctions <- function(distList, matchFunEnv) {
  for (thisDist in distList) {
    pFun <- paste0("p", thisDist)
    qFun <- paste0("q", thisDist)
    rFun <- paste0("r", thisDist)
    dFun <- paste0("d", thisDist)

    eval(substitute(matchFunctions[[dFun]] <- DFUN, list(DFUN = as.name(dFun))))
    eval(substitute(matchFunctions[[rFun]] <- RFUN, list(RFUN = as.name(rFun))))
    if (exists(qFun)) {
      eval(substitute(matchFunctions[[qFun]] <- QFUN, list(QFUN = as.name(qFun))))
    }
    if (exists(pFun)) {
      eval(substitute(matchFunctions[[pFun]] <- PFUN, list(PFUN = as.name(pFun))))
    }
  }
}

# addDistList2matchFunctions(matchDistList, matchFunctions)

# 	processKeyword function to be called by nfProc
processKeyword <- function(code, nfProc, RCfunProc) {
  thisKeywordInfo <- keywordList[[as.character(code[[1]])]]
  if (!is.null(thisKeywordInfo)) {
    return(thisKeywordInfo$processor(code, nfProc, RCfunProc))
  }
  return(code)
}

processKeywordCodeMemberFun <- function(code, nfProc, RCfunProc) { ## handle cases like a$b(c) as one unit
  ## this includes nf$method()
  ## nfList[[i]]$method
  ## model$calculate(nodes)
  dollarSignPart <- code[[1]]
  objectPart <- dollarSignPart[[2]]

  if (deparse(dollarSignPart[[3]]) == "new") {
    ## nimbleListGen$new(...) is handled during compilation (see MethodCall_LAT_impl).
    ## Recurse only on the arguments, which may need processing (e.g. model$calculate(nodes)).
    for (i in seq_along(code)[-1]) code[[i]] <- processKeywords_recurse(code[[i]], nfProc, RCfunProc)
    return(code)
  }

  isModel <- FALSE
  if (length(objectPart) != 1) {
    isModel <- FALSE
  } ## a case like a[[i]]$b(), which can only be a nimbleFunction list
  else {
    symObj <- nfProc$setupSymTab$getSymbol(as.character(objectPart))
    if (is.null(symObj)) {
      return(code) # nimble errors out in this case, but we pass it through because it may be handled in more different ways.
      #      stop(paste0("In processKeywordCodeMemberFun: not sure what to do with ", deparse(code)))
    }
    if (inherits(symObj, "symbolModel")) {
      isModel <- TRUE
    }
  }
  if (isModel) {
    thisKeywordInfo <- keywordListModelMemberFuns[[as.character(dollarSignPart[[3]])]]
    if (is.null(thisKeywordInfo)) stop(paste0("In processKeywordCodeMemberFun, don't know what do with: ", deparse(code)))
    rearrangedCode <- thisKeywordInfo$processor(code, nfProc)
    rearrangedCode <- matchKeywordCode(rearrangedCode, nfProc)
    return(processKeywords_recurse(rearrangedCode, nfProc, RCfunProc))
  } else {
    ## same as processKeywords_recurse
    ## first line here creates something like nfMethod(model, method)(args)
    ## which is handled as a chainedCall in later processing
    code[[1]] <- processKeywords_recurse(code[[1]], nfProc, RCfunProc)
    cl <- length(code)
    if (cl >= 2) {
      for (i in 2:cl) {
        code[[i]] <- processKeywords_recurse(code[[i]], nfProc, RCfunProc)
      }
    }
    return(code)
  }
}

processKeywords_recurse <- function(code, nfProc = NULL, RCfunProc) {
  cl <- length(code)
  if (cl == 1) {
    if (is.call(code)) {
      if (length(code[[1]]) > 1) {
        if (deparse(code[[1]][[1]] == "$")) {
          code <- processKeywordCodeMemberFun(code, nfProc, RCfunProc)
        } else {
          code[[1]] <- processKeywords_recurse(code[[1]], nfProc, RCfunProc)
        }
      }
    }
    return(code)
  }

  if (length(code[[1]]) == 1) {
    code <- processKeyword(code, nfProc, RCfunProc)
  }

  cl <- length(code)

  if (is.call(code)) {
    if (length(code[[1]]) > 1) {
      if (deparse(code[[1]][[1]] == "$")) {
        code <- processKeywordCodeMemberFun(code, nfProc, RCfunProc) ## case like model$calculate(nodes)
        return(code) ## don't recurse on arguments of anything in this category
      }
      code[[1]] <- processKeywords_recurse(code[[1]], nfProc, RCfunProc)
    }
    if (cl >= 2) {
      for (i in 2:cl) {
        code[[i]] <- processKeywords_recurse(code[[i]], nfProc, RCfunProc)
      }
    }
  }
  return(code)
}

##### 	SETUPCODE TEMPLATES

# wrtVector_setupCodeTemplate <- setupCodeTemplateClass(
#   makeName = function(argList) {
#     Rname2CppName(paste0(
#       "wrtVec_",
#       deparse(argList$fxn),
#       paste(deparse(argList$wrt), sep = "_"),
#       "_"
#     ))
#   },
#   codeTemplate = quote({
#     WRTVEC <- nimble:::convertWrtArgToIndices(
#       WRT, # code$wrt
#       DERIVMETHODARGS,
#       FXNNAME
#     )
#     if (length(WRTVEC) == 1) {
#       WRTVEC <- c(WRTVEC, -1)
#     }
#   }),
#   makeCodeSubList = function(resultName, argList) {
#     list(
#       WRTVEC = as.name(resultName),
#       WRT = argList$wrt,
#       DERIVMETHODARGS = argList$derivMethodArgs,
#       FXNNAME = deparse(argList$fxnCall)
#     ) ## argList$vector)
#   }
# )

# length_char_SetupTemplate <- setupCodeTemplateClass(
#   makeName = function(argList) {
#     Rname2CppName(paste0(paste("length", deparse(argList$string), sep = "_"), "_KNOWN_"))
#   },
#   codeTemplate = quote(LENGTHNAME <- CODE),
#   makeCodeSubList = function(resultName, argList) {
#     list(
#       LENGTHNAME = as.name(resultName),
#       CODE = argList$code
#     )
#   }
# )

multiCopier_setupCodeTemplate <- setupCodeTemplate(
  # Note to programmer: required fields of argList are model, nodes and logProb
  makeSetupNames = function(argList, ...) {
    # For a modelValues source with logProb expansion, the model used for it is part of the name.
    usesModel <- identical(argList$sourceType, "modelValues") &&
      (isTRUE(argList$logProb) || isTRUE(argList$logProbOnly))
    nameParts <- c(
      deparse(argList$source),
      if (is.null(argList$nodesTag)) paste(deparse(argList$nodes), collapse = "") else argList$nodesTag,
      "multCopy_logProb",
      deparse(argList$logProb),
      "LPO", deparse(argList$logProbOnly),
      if (usesModel) c("model", deparse(argList$model)),
      argList$roleTag
    )
    c(
      Rname2CppName(paste(nameParts, collapse = "_")),
      as.character(argList$source)
    )
  },
  initCodeTemplate = quote({
    cppLiteral(CODE)
  }),
  makeInitCodeSubList = function(fields, setupNames, argList, ...) {
    code <- paste0(setupNames[1], "->init(", setupNames[2], ");")
    list(
      CODE = code
    )
  },
  # makeFields = function(argList, ...) {
  #   fieldName <- Rname2CppName(paste(deparse(argList$model),
  #     deparse(argList$nodes),
  #     "access_logProb",
  #     deparse(argList$logProb),
  #     "LPO",
  #     deparse(argList$logProbOnly),
  #     "nCobj", sep = "_"))
  #   list("nimbleModel:::multiCopier_nClass()") |> setNames(fieldName)
  # },
  # Move makeCopierList to nimbleModel
  setupCodeTemplate = quote(ACCESSNAME <- nimbleModel::makeMultiCopier(
    source = SOURCE,
    nodes = NODES,
    sourceType = SOURCETYPE,
    logProb = LOGPROB,
    logProbOnly = LOGPROBONLY,
    model = MODEL
  )),
  makeSetupCodeSubList = function(setupNames, argList, ...) {
    list(
      ACCESSNAME = as.name(setupNames[1]),
      SOURCE = argList$source,
      SOURCETYPE = argList$sourceType,
      NODES = argList$nodes,
      LOGPROB = if (is.null(argList$logProb)) FALSE else argList$logProb,
      LOGPROBONLY = if (is.null(argList$logProbOnly)) FALSE else argList$logProbOnly,
      MODEL = argList$model
    )
  }
)

# copierVector_setupCodeTemplate <- setupCodeTemplateClass(
#   makeName = function(argList) {
#     Rname2CppName(paste0(argList$accessFrom_name, "_", argList$accessTo_name))
#   },
#   codeTemplate = quote(COPIERNAME <- nimble:::copierVector(ACCESS_FROM, ACCESS_TO, ISMVFROM, ISMVTO)),
#   makeCodeSubList = function(resultName, argList) {
#     list(
#       COPIERNAME = as.name(resultName),
#       ACCESS_FROM = as.name(argList$accessFrom_name),
#       ACCESS_TO = as.name(argList$accessTo_name),
#       ISMVFROM = as.integer(argList$isMVfrom),
#       ISMVTO = as.integer(argList$isMVto)
#     )
#   }
# )


# modelValuesAccessorVector_setupCodeTemplate <- setupCodeTemplateClass(
#   # Note to programmer: required fields of argList are modelValues, nodes and logProb
#   makeName = function(argList) {
#     Rname2CppName(paste(deparse(argList[["modelValues"]]), deparse(argList$nodes), "access_logProb", deparse(argList$logProb), "LPO", deparse(argList$logProbOnly), deparse(argList$row), sep = "_"))
#   },
#   codeTemplate = quote(ACCESSNAME <- nimble:::modelValuesAccessorVector(MODEL, NODES, logProb = LOGPROB, logProbOnly = LOGPROBONLY)),
#   makeCodeSubList = function(resultName, argList) {
#     list(
#       ACCESSNAME = as.name(resultName),
#       MODEL = argList[["modelValues"]],
#       NODES = argList$nodes,
#       LOGPROB = argList$logProb,
#       LOGPROBONLY = argList$logProbOnly
#     )
#   }
# )


# nodeFunctionVector_WithDerivsOutput_SetupTemplate <- setupCodeTemplateClass(
#   makeName = function(argList) {
#     Rname2CppName(paste(deparse(argList$model),
#       deparse(argList$nodes),
#       "nodeFxnVector_WithDerivsOutput", ## The "_derivs_" tag is used later to determine the right class - klugey
#       deparse(argList$includeData),
#       if (argList$sortUnique) "SU" else "notSU",
#       "_derivs_",
#       sep = "_"
#     ))
#   },
#   codeTemplate = quote(
#     NODEFXNVECNAME <- nimble:::nodeFunctionVector_WithDerivsOutputNodes(
#       model = MODEL,
#       calcNodes = CALCNODES,
#       excludeData = EXCLUDEDATA,
#       sortUnique = SORTUNIQUE
#     )
#   ),
#   makeCodeSubList = function(resultName, argList) {
#     list(
#       NODEFXNVECNAME = as.name(resultName),
#       MODEL = argList$model,
#       CALCNODES = argList$nodes,
#       EXCLUDEDATA = !argList$includeData,
#       SORTUNIQUE = argList$sortUnique
#     )
#   }
# )


# nodeFunctionVector_DerivsModelUpdateNodes_SetupTemplate <- setupCodeTemplateClass(
#   makeName = function(argList) {
#     Rname2CppName(paste(deparse(argList$model),
#       deparse(argList[["updateNodes"]]),
#       deparse(argList[["constantNodes"]]),
#       "nodeFxnVector_DerivsModelUpdateNodes_derivs_", ## The "_derivs_" tag is used later to determine the right class - klugey
#       sep = "_"
#     ))
#   },
#   codeTemplate = quote(
#     NODEFXNVECNAME <- nimble:::nodeFunctionVector_DerivsModelUpdateNodes(
#       model = MODEL,
#       updateNodes = UPDATENODES,
#       constantNodes = CONSTANTNODES
#     )
#   ),
#   makeCodeSubList = function(setupNames, argList) {
#     list(
#       NODEFXNVECNAME = as.name(setupNames[1]),
#       MODEL = argList$model,
#       UPDATENODES = argList[["updateNodes"]],
#       CONSTANTNODES = argList[["constantNodes"]]
#     )
#   }
# )

boundID_SetupTemplate <- setupCodeTemplate(
  # Note to programmer: required fields of argList are model, node and bound
  makeSetupNames = function(argList, ...) {
    Rname2CppName(paste(deparse(argList$model),
      deparse(argList$nodes),
      deparse(argList$bound),
      "boundID",
      sep = "_"
    ))
  },
  setupCodeTemplate = quote(
    BOUNDIDNAME <- if (BOUND == "lower") 1 else if (BOUND == "upper") 2 else stop("bound must be either 'lower' or 'upper'.") # boundIDs as in nimbleModel
  ),
  makeSetupCodeSubList = function(setupNames, argList, ...) {
    list(
      BOUNDIDNAME = as.name(setupNames[1]),
      BOUND = argList$bound
    )
  }
)

paramID_SetupTemplate <- setupCodeTemplate(
  makeFields = function(argList, ...) {
    fieldName <- Rname2CppName(paste(deparse(argList$model),
      deparse(argList$nodes),
      deparse(argList$param),
      "paramID",
      sep = "_"
    ))
    list("integerScalar") |> setNames(fieldName)
  },
  initCodeTemplate = quote({
    PARAMIDNAME <- MODEL$getParamID_impl(INSTRLISTNAME$instr_nList[[1]], PARAM)
  }),
  makeInitCodeSubList = function(fields, setupNames, argList, ...) {
    list(
      PARAMIDNAME = as.name(names(fields)[1]),
      MODEL = argList$model,
      INSTRLISTNAME = argList$instrListName,
      PARAM = argList$param
    )
  }
)

# Formerly nodeFunctionVector_SetupTemplate
nodeInstrList_SetupTemplate <- setupCodeTemplate(
  # convert calculate(model, nodes) to
  # setup code: model_nodes_instr <- nimbleModel::makeInstrList(model, nodes)
  # run code: model$calculate(model_nodes_instr)
  makeSetupNames = function(argList, ...) {
    Rname2CppName(paste(deparse(argList$model),
      deparse(argList$nodes),
      "instrList_incDat",
      deparse(argList$includeData),
      if (argList$sortUnique) "SU" else "notSU",
      if (is.null(argList$wrtNodes)) "" else "_derivs_",
      sep = "_"
    ))
  },
  setupCodeTemplate = quote(
    INSTRLISTNAME <- nimbleModel::makeInstrList(
      model = MODEL,
      input = NODES,
      # wrtNodes = WRTNODES,
      includeData = INCLUDEDATA
      # ,
      # sortUnique = SORTUNIQUE,
      # errorContext = ERRORCONTEXT
    )
  ),
  makeSetupCodeSubList = function(setupNames, argList, ...) {
    list(
      INSTRLISTNAME = as.name(setupNames[1]),
      MODEL = argList$model,
      NODES = argList$nodes,
      # WRTNODES = argList$wrtNodes,
      INCLUDEDATA = argList$includeData
      # ,
      # SORTUNIQUE = argList$sortUnique,
      # ERRORCONTEXT = argList$errorContext
    )
  }
)

allNodesInstrList_SetupTemplate <- setupCodeTemplate(
  # For calculate(model), calculateDiff(model), getLogProb(model) and simulate(model)
  # with no nodes: the instrList for the whole model. calculate, calculateDiff and getLogProb
  # (includeData = TRUE) share one instrList.
  makeSetupNames = function(argList, ...) {
    Rname2CppName(paste(deparse(argList$model),
      "allNodes_instrList_incDat",
      deparse(argList$includeData),
      sep = "_"
    ))
  },
  setupCodeTemplate = quote(
    INSTRLISTNAME <- nimbleModel::makeAllNodesInstrList(
      model = MODEL,
      includeData = INCLUDEDATA
    )
  ),
  makeSetupCodeSubList = function(setupNames, argList, ...) {
    list(
      INSTRLISTNAME = as.name(setupNames[1]),
      MODEL = argList$model,
      INCLUDEDATA = argList$includeData
    )
  }
)

simulateIndexedDataCheck_SetupTemplate <- setupCodeTemplate(
  # For simulate(model, nodes[i], includeData = FALSE) (or with includeData not a literal TRUE),
  # which uses the same instrList as calculate(model, nodes[i]), ignoring includeData.
  # This adds setup code that warns if nodes includes data nodes (see warnSimulateIndexedData).
  # No setup output (C++ field) is made.
  makeID = function(argList, ...) {
    Rname2CppName(paste(deparse(argList$model),
      deparse(argList$nodes),
      "simulateIndexed_incDat",
      deparse(argList$includeData),
      "dataChecked",
      sep = "_"
    ))
  },
  setupCodeTemplate = quote(
    nimble2:::warnSimulateIndexedData(
      model = MODEL,
      nodes = NODES,
      includeData = INCLUDEDATA,
      errorContext = ERRORCONTEXT
    )
  ),
  makeSetupCodeSubList = function(setupNames, argList, ...) {
    list(
      MODEL = argList$model,
      NODES = argList$nodes,
      INCLUDEDATA = argList$includeData,
      ERRORCONTEXT = argList$errorContext
    )
  }
)

# Run in setup code for simulate(model, nodes[i], includeData = ...).
# includeData is ignored for indexed nodes, so warn if it is FALSE and nodes includes
# data nodes (a node is data if any of its elements is data; see model$isData).
warnSimulateIndexedData <- function(model, nodes, includeData, errorContext = "") {
  # includeData is evaluated here, in setup code. It fails if it uses a variable only known
  # when the method is run, such as one of its arguments.
  includeData <- tryCatch(includeData, error = function(e) {
    stop("In ", errorContext, ", includeData could not be evaluated in setup code (",
      conditionMessage(e), "). It must be evaluated in setup code and cannot be changed ",
      "in run code.",
      call. = FALSE
    )
  })
  if (!(is.logical(includeData) && length(includeData) == 1 && !is.na(includeData))) {
    stop("In ", errorContext, ", includeData must be TRUE or FALSE.", call. = FALSE)
  }
  if (!includeData && any(unlist(model$isData(nodes)))) {
    warning(
      "In ", errorContext, ", nodes includes data nodes. ",
      "With indexed nodes (e.g. nodes[i]), includeData = FALSE is ignored. ",
      "Use includeData = TRUE to avoid this warning.",
      call. = FALSE
    )
  }
  invisible(NULL)
}

valuesNodeCheck_SetupTemplate <- setupCodeTemplate(
  # For values(model, nodes[i], mode = "node"), which uses the same instrList as
  # calculate(model, nodes[i]) (from nodeInstrList_SetupTemplate, so it is shared).
  # This adds a check that nodes has no RHS-only elements or logProb variables.
  # The check is separate from the instrList setup code because that code may already
  # have been added (without the check) by a calculate(model, nodes[i]) call.
  # Its makeID tag keeps two values() calls with the same model and nodes from repeating
  # the check, and no setup output (C++ field) is made.
  makeID = function(argList, ...) {
    Rname2CppName(paste(deparse(argList$model),
      deparse(argList$nodes),
      "valuesNode_checked",
      sep = "_"
    ))
  },
  setupCodeTemplate = quote(
    nimbleModel::check_values_node_input(
      model = MODEL,
      nodes = NODES
    )
  ),
  makeSetupCodeSubList = function(setupNames, argList, ...) {
    list(
      MODEL = argList$model,
      NODES = argList$nodes
    )
  }
)

# nodeFunctionVector_SetupTemplate_old <- setupCodeTemplateClass(
#   # Note to programmer: required fields of argList are model, nodes and includeData
#   makeName = function(argList) {
#     Rname2CppName(paste(deparse(argList$model),
#       deparse(argList$nodes),
#       "nodeFxnVector_includeData",
#       deparse(argList$includeData),
#       if (argList$sortUnique) "SU" else "notSU",
#       if (is.null(argList$wrtNodes)) "" else "_derivs_",
#       sep = "_"
#     ))
#   },
#   codeTemplate = quote(
#     NODEFXNVECNAME <- nimble:::nodeFunctionVector(
#       model = MODEL,
#       nodeNames = NODES,
#       wrtNodes = WRTNODES,
#       excludeData = EXCLUDEDATA,
#       sortUnique = SORTUNIQUE,
#       errorContext = ERRORCONTEXT
#     )
#   ),
#   makeCodeSubList = function(resultName, argList) {
#     list(
#       NODEFXNVECNAME = as.name(resultName),
#       MODEL = argList$model,
#       NODES = argList$nodes,
#       WRTNODES = argList$wrtNodes,
#       EXCLUDEDATA = !argList$includeData,
#       SORTUNIQUE = argList$sortUnique,
#       ERRORCONTEXT = argList$errorContext
#     )
#   }
# )


# paramInfo_SetupTemplate <- setupCodeTemplateClass(
#   # Note to programmer: required fields of argList are model, node and param
#   makeName = function(argList) {
#     Rname2CppName(paste(deparse(argList$model), deparse(argList$node), deparse(argList$param), "paramInfo", sep = "_"))
#   },
#   makeOtherNames = function(name, argList) {
#     Rname2CppName(paste0(name, "_ID"))
#   },
#   codeTemplate = quote({
#     PARAMINFONAME <- nimble:::makeParamInfo(model = MODEL, nodes = NODE, param = PARAM, vector = HASINDEX)
#     PARAMIDNAME <- PARAMINFONAME$paramID
#     PARAMINFONAME$paramID <- NULL
#   }),
#   makeCodeSubList = function(resultName, argList) {
#     list(
#       PARAMINFONAME = as.name(resultName),
#       PARAMIDNAME = as.name(paste0(resultName, "_ID")),
#       MODEL = argList$model,
#       NODE = argList$node,
#       PARAM = argList$param,
#       HASINDEX = argList$hasIndex
#     )
#   }
# )

# boundInfo_SetupTemplate <- setupCodeTemplateClass(
#   # Note to programmer: required fields of argList are model, node and param
#   makeName = function(argList) {
#     Rname2CppName(paste(deparse(argList$model), deparse(argList$node), deparse(argList$bound), "boundInfo", sep = "_"))
#   },
#   makeOtherNames = function(name, argList) {
#     Rname2CppName(paste0(name, "_ID"))
#   },
#   codeTemplate = quote({
#     BOUNDINFONAME <- nimble:::makeBoundInfo(MODEL, NODE, BOUND)
#     BOUNDIDNAME <- BOUNDINFONAME$boundID
#     BOUNDINFONAME$boundID <- NULL
#   }),
#   makeCodeSubList = function(resultName, argList) {
#     list(
#       BOUNDINFONAME = as.name(resultName),
#       BOUNDIDNAME = as.name(paste0(resultName, "_ID")),
#       MODEL = argList$model,
#       NODE = argList$node,
#       BOUND = argList$bound
#     )
#   }
# )

# allLHSNodes_SetupTemplate <- setupCodeTemplateClass(
#   # Note to programmer: required fields of argList are model
#   makeName = function(argList) {
#     Rname2CppName(paste("allLHSnodes", deparse(argList$model), sep = "_"))
#   },
#   codeTemplate = quote(NODENAMES <- MODEL$getMaps("nodeNamesLHSall")),
#   makeCodeSubList = function(resultName, argList) {
#     list(
#       NODENAMES = as.name(resultName),
#       MODEL = argList$model
#     )
#   }
# )

# allModelNodes_SetupTemplate <- setupCodeTemplateClass(
#   # Note to programmer: required fields of argList are model
#   makeName = function(argList) {
#     Rname2CppName(paste("allModelNodes", deparse(argList$model), sep = "_"))
#   },
#   codeTemplate = quote(NODENAMES <- MODEL$getVarNames()),
#   makeCodeSubList = function(resultName, argList) {
#     list(
#       NODENAMES = as.name(resultName),
#       MODEL = argList$model
#     )
#   }
# )

# allModelValuesVars_SetupTemplate <- setupCodeTemplateClass(
#   # Note to programmer: required fields of argList are modelValues
#   makeName = function(argList) {
#     Rname2CppName(paste("allMVVars", deparse(argList$modelValues), sep = "_"))
#   },
#   codeTemplate = quote(NODENAMES <- MODELVALUES$getVarNames(includeLogProb = FALSE)),
#   makeCodeSubList = function(resultName, argList) {
#     list(
#       NODENAMES = as.name(resultName),
#       MODELVALUES = argList$modelValues
#     )
#   }
# )

singleVarAccess_SetupTemplate <- setupCodeTemplate(
  # Note to progammer: required fields of argList are 'code' (raw code to be processed), model and var
  makeFields = function(argList, ...) {
    fieldName <- Rname2CppName(deparse(argList$code))
    list("ETaccessor") |> setNames(fieldName)
  },
  initCodeTemplate = quote({
    FIELDNAME <- MODEL[[VAR]]
  }),
  makeInitCodeSubList = function(fields, setupNames, argList, ...) {
    list(
      FIELDNAME = as.name(names(fields)[1]),
      MODEL = argList$model,
      VAR = argList$var
    )
  }
)

singleModelIndexAccess_SetupTemplate <- setupCodeTemplate(
  makeID = function(argList, ...) {
    Rname2CppName(deparse(argList$code))
  },
  makeSetupNames = function(argList, ...) {
    baseName <- makeID(argList, ...)
    varName <- paste0(baseName, "_varName")
    modelName <- deparse(argList$model) # force retaining it since it will only appear in nCpp and so not be found by all.names().
    indsName <- paste0(baseName, "_inds")
    c(varName, modelName, indsName)
  },
  setupCodeTemplate = quote({
    VARANDINDICES <- nimbleModel::getVarIndsInfo(NODEVARNAME, MODEL)
    VARNAME <- VARANDINDICES$varName
    INDSNAME <- INDS_VALUE |> setNimType(list(nDim = 1, type = "integer"))
  }),
  makeSetupCodeSubList = function(setupNames, argList, ...) {
    baseName <- makeID(argList, ...)
    subList <- list(
      VARANDINDICES = as.name(paste0(baseName, "_varAndIndices")),
      VARNAME = as.name(setupNames[1]),
      INDSNAME = as.name(setupNames[3]),
      NODEVARNAME = argList$nodeExpr,
      MODEL = argList$model
    )
    subList$INDS_VALUE <- if (isTRUE(argList$flex)) {
      # model[[v, as = T]] with scalar T: v may be any block with one element
      # (e.g. z[3:3, 2]), so check that and convert it to one index per dimension.
      substitute(nimble2:::varIndsInfoToScalarInds(VARANDINDICES, MODEL), subList)
    } else {
      # Every index is a single index here (nDim is 0), so the starts are the indices.
      substitute(VARANDINDICES$inds[, 1], subList)
    }
    subList
  },
  makeFields = function(argList, ...) {
    baseName <- makeID(argList, ...)
    scalar_node_ptr_name <- paste0(baseName, "_nodePtr")
    #     inds_name <- paste0(baseName, "_inds")
    newSym <- symbolDptr$new()
    #     list(newSym, "integerVector") |> setNames(c(scalar_node_ptr_name, inds_name))
    list(newSym) |> setNames(c(scalar_node_ptr_name))
  },
  initCodeTemplate = quote({
    nCpp(CODE)
  }),
  makeInitCodeSubList = function(fields, setupNames, argList, ...) {
    SCALAR_NODE_PTR <- names(fields)[1]
    MODEL <- argList$model |> deparse()
    NODEVARNAME <- setupNames[1]
    INDS <- setupNames[3]
    code <- paste0(
      SCALAR_NODE_PTR,
      " = make_scalarPtr_from_var_inds(", MODEL, ", ",
      NODEVARNAME, ", ", INDS, ", true)"
    ) # true says to substract ones from the R indices.
    list(CODE = code)
  }
)

map_SetupTemplate <- setupCodeTemplate(
  # This case handles m[[v]] where v is a variable name.
  makeID = function(argList, ...) {
    Rname2CppName(deparse(argList$code))
  },
  makeSetupNames = function(argList, ...) {
    nodeIsLiteral <- isTRUE(argList$nodeIsLiteral)
    baseName <- makeID(argList, ...)
    varName <- if (nodeIsLiteral) NULL else paste0(baseName, "_varName")
    modelName <- deparse(argList$model) # force retaining it since it will only appear in nCpp and so not be found by all.names().
    indsName <- paste0(baseName, "_inds")
    c(varName = varName, modelName = modelName, indsName = indsName)
  },
  setupCodeTemplate = quote({
    VARANDINDICES <- nimbleModel::getVarIndsInfo(NODEVARNAME, MODEL)
    VARNAME_EXPR
    INDSNAME <- VARANDINDICES$inds |>
      setNimType(list(nDim = 2, type = "integer"))
    NULL
  }),
  makeSetupCodeSubList = function(setupNames, argList, ...) {
    nodeIsLiteral <- isTRUE(argList$nodeIsLiteral)
    baseName <- makeID(argList, ...)
    subList <- list(
      VARANDINDICES = as.name(paste0(baseName, "_varAndIndices")),
      VARNAME_EXPR = NULL,
      INDSNAME = as.name(setupNames["indsName"]),
      NODEVARNAME = argList$nodeExpr,
      MODEL = argList$model
    )
    if (!nodeIsLiteral) {
      subList$VARNAME_EXPR <-
        substitute(
          VARNAME <- VARANDINDICES$varName,
          c(subList, list(VARNAME = as.name(setupNames["varName"])))
        )
    }
    subList
  },
  makeFields = function(argList, ...) {
    baseName <- makeID(argList, ...)
    STMname <- paste0(baseName, "_STM")
    newSym <- nCompiler::type2symbol(double(nDim = argList$nDim, isBlockRef = TRUE, interface = FALSE))
    list(newSym) |> setNames(c(STMname))
  },
  initCodeTemplate = quote({
    nCpp(CODE)
  }),
  makeInitCodeSubList = function(fields, setupNames, argList, ...) {
    STM <- names(fields)[1]
    MODEL <- setupNames["modelName"]
    # NODEVARNAME <- setupNames["varName"]
    nodeIsLiteral <- isTRUE(argList$nodeIsLiteral)
    NODEVARNAME <- if (nodeIsLiteral) {
      paste0("\"", nimbleModel::getVarIndsInfo(argList$nodeExpr)$varName, "\"")
    } else {
      setupNames["varName"]
    }
    INDS <- setupNames["indsName"]
    code <- paste0(
      "rebind_STM_from_var_inds(",
      STM, ", ",
      MODEL, ", ",
      NODEVARNAME, ", ",
      INDS, ", true",
      # For model[[v, as = T]], flex = true matches the block to T's nDim by the flex rule.
      if (isTRUE(argList$flex)) ", true" else "",
      ")"
    ) # true says to substract ones from the R indices.
    list(CODE = code)
  }
)

singleModelValuesAccessor_SetupTemplate <- setupCodeTemplate(
  makeID = function(argList, ...) {
    Rname2CppName(deparse(argList$code))
  },
  makeSetupNames = function(argList, ...) {
    mvName <- as.character(argList$modelValues) # force retaining it since it will only appear in nCpp and so not be found by all.names().
    c(mvName = mvName)
  },
  makeFields = function(argList, ...) {
    baseName <- makeID(argList, ...)
    nList_name <- paste0(baseName, "_nList")
    newSym <- nCompiler:::type2symbol(nCompiler:::nListBase_nClass())
    list(newSym) |> setNames(c(nList_name))
  },
  initCodeTemplate = quote({
    # literal C++: nListBase_obj = interface_ptr_2_nList_ptr(modelValues->get_interface_ptr(var_name))
    nCpp(CODE)
  }),
  makeInitCodeSubList = function(fields, setupNames, argList, ...) {
    nListBase_obj_name <- names(fields)[1]
    mvName <- as.character(argList$modelValues)
    varName <- argList$var
    if (is.character(varName)) {
      varName <- paste0("\"", varName, "\"")
    } else {
      varName <- as.character(varName)
    }

    code <- paste0(
      nListBase_obj_name,
      " = interface_ptr_2_nList_ptr(",
      mvName,
      "->get_interface_ptr(",
      varName,
      "))"
    )
    list(CODE = code)
  }
)
# singleModelIndexAccess_SetupTemplate <- setupCodeTemplateClass(
#   # Note to progammer: required fields of argList are code, varAndIndices, node (character) and model(expression)
#   makeOtherNames = function(name, argList) {
#     paste0(name, "_flatIndex")
#   },
#   makeName = code2Name_fromArgList,
#   codeTemplate = quote({
#     VARANDINDICES <- nimble:::nimbleInternalFunctions$getVarAndIndices(NODEVARNAME)
#     NEWVARNAME <- as.character(VARANDINDICES$varName)
#     MFLATINDEX <- nimble:::varAndIndices2flatIndex(VARANDINDICES, MODELVAREXPR$getVarInfo(NEWVARNAME))
#     VARACCESSOR <- nimble:::singleVarAccess(MODELVAREXPR, NEWVARNAME, useSingleIndex = TRUE)
#   }),
#   makeCodeSubList = function(resultName, argList) {
#     list(
#       VARACCESSOR = as.name(resultName),
#       VARANDINDICES = as.name(paste0(resultName, "_varAndIndices")),
#       NEWVARNAME = as.name(paste0(resultName, "_newVarName")),
#       NODEVARNAME = argList$nodeExpr,
#       MFLATINDEX = as.name(paste0(resultName, "_flatIndex")),
#       MODELVAREXPR = argList$model
#     )
#   }
# )

# map_SetupTemplate <- setupCodeTemplateClass(
#   # Note to programmer: required fields of argList are code, model
#   makeName = code2Name_fromArgList,
#   makeOtherNames = function(name, argList) {
#     output <- character()
#     output[1] <- paste0(name, "_strides")
#     output[2] <- paste0(name, "_offset")
#     output[3] <- paste0(name, "_sizes")
#     return(output)
#   },
#   codeTemplate = quote({
#     VARANDINDICES <- nimble:::nimbleInternalFunctions$getVarAndIndices(NODEVARNAME)
#     NEWVARNAME <- as.character(VARANDINDICES$varName)
#     map_SetupTemplate_vi <- MODEL$getVarInfo(NEWVARNAME)
#     map_SetupTemplate_mapParts <- nimble:::varAndIndices2mapParts(VARANDINDICES, map_SetupTemplate_vi$maxs, map_SetupTemplate_vi$nDim)
#     MSTRIDES <- map_SetupTemplate_mapParts$strides
#     MOFFSET <- map_SetupTemplate_mapParts$offset
#     MSIZES <- map_SetupTemplate_mapParts$sizes
#     VARACCESSOR <- nimble:::singleVarAccess(model, NEWVARNAME)
#   }),
#   makeCodeSubList = function(resultName, argList) {
#     list(
#       VARACCESSOR = as.name(resultName),
#       NODEVARNAME = argList$nodeExpr,
#       NEWVARNAME = as.name(paste0(resultName, "_newVarName")),
#       VARANDINDICES = as.name(paste0(resultName, "_varAndIndices")),
#       MODEL = argList$model,
#       MSTRIDES = as.name(paste0(resultName, "_strides")),
#       MOFFSET = as.name(paste0(resultName, "_offset")),
#       MSIZES = as.name(paste0(resultName, "_sizes"))
#     )
#   }
# )

# singleModelValuesAccessor_SetupTemplate <- setupCodeTemplateClass(
#   # Note to programmer: required fields of argList are modelValues, var, row, code
#   makeName = code2Name_fromArgList,
#   codeTemplate = quote({
#     MVACCESS <- nimble:::singleModelValuesAccess(MODELVALUES, VAR)
#   }),
#   makeCodeSubList = function(resultName, argList) {
#     list(
#       MVACCESS = as.name(resultName),
#       MODELVALUES = argList$modelValues,
#       VAR = argList$var
#     )
#   }
# )


#### KEYWORD PROCESSING UTILITIES


isCodeArgBlank <- function(code, arg) {
  # return(nchar(code[[arg]]) == 0)
  return(is.null(code[[arg]]))
}

# Utility functions to make things a little neater
isKeywordCaseHandled <- function(template, argList, nfProc) {
  uniqueID <- template$makeID(argList)
  if (is.null(uniqueID)) {
    stop("In isKeywordCaseHandled, template$makeID returned NULL.")
  }
  uniqueID %in% nfProc$keywordCaseIDs
}
# addSetupCodeNames <- function(name, otherNames, nfProc) {
#   nfProc$newSetupOutputNames <- c(name, otherNames, nfProc$newSetupOutputNames)
# }
# addFieldNames <- function(fieldName, otherFieldNames, nfProc) {
#   nfProc$newFieldNames <- c(fieldName, otherFieldNames, nfProc$newFieldNames)
# }
# addBlockFromCppName <- function(name, nfProc) {
#   nfProc$blockFromCppNames <- c(name, nfProc$blockFromCppNames)
# }
# addNewCode <- function(name, subList, template, nfProc) {
#   nfProc$newSetupCode[[name]] <- eval(substitute(substitute(TEMPLATE, subList), list(TEMPLATE = template$codeTemplate)))
# }
# addNewInitCode <- function(fieldName, subList, template, nfProc) {
#   nfProc$new_init_code[[fieldName]] <- eval(substitute(substitute(TEMPLATE, subList), list(TEMPLATE = template$ctorCodeTemplate)))
# }
# addFieldTypes <- function(fieldName, subList, template, nfProc) {
#   fieldTypes <- template$makeFieldTypes(fieldName, subList)
#   nfProc$newFieldTypes <- c(nfProc$newFieldTypes, fieldTypes)
# }

addNecessarySetupAndInitCode <- function(
  template, argList,
  nfProc, allowToCpp = TRUE
) {
  if (is.null(nfProc)) {
    stop("Trying to add setup code for a nimbleFunction with no setup code.")
  }
  if (!isKeywordCaseHandled(template, argList, nfProc)) {
    uniqueID <- template$makeID(argList)
    newSetupNames <- template$makeSetupNames(argList)
    nfProc$newSetupOutputNames <- c(newSetupNames, nfProc$newSetupOutputNames)
    if (!is.null(template$setupCodeTemplate)) {
      subList <- template$makeSetupCodeSubList(newSetupNames, argList)
      nfProc$newSetupCode[[uniqueID]] <-
        eval(substitute(
          substitute(TEMPLATE, subList),
          list(TEMPLATE = template$setupCodeTemplate)
        ))
      # allowToCpp feature may become unnecessary.
      if (!allowToCpp) {
        nfProc$blockFromCppNames <- c(
          newSetupNames[1],
          nfProc$blockFromCppNames
        )
      }
    }
    newFields <- template$makeFields(argList)
    nfProc$newFields <- c(newFields, nfProc$newFields)
    if (!is.null(template$initCodeTemplate)) {
      subList <- template$makeInitCodeSubList(newFields, newSetupNames, argList)
      nfProc$newInitCode[[uniqueID]] <-
        eval(substitute(
          substitute(TEMPLATE, subList),
          list(TEMPLATE = template$initCodeTemplate)
        ))
    }
    nfProc$keywordCaseIDs <- c(uniqueID, nfProc$keywordCaseIDs)
  }
}

getSymObj_recurse <- function(code, symTab, recurse = FALSE) { # code will be like a$b$c with expectation all are NF or NL
  if (length(code) > 1) {
    if (deparse(code[[1]]) != "$") {
      return(NULL)
    } ## This is valid if we have makeNewNimbleListObject(...)$member or foo()$member
    firstArg <- code[[2]]
    memberName <- deparse(code[[3]])
    symTab <- getSymObj_recurse(firstArg, symTab, recurse = TRUE) ## when recursing, return the symTab
  } else {
    memberName <- deparse(code)
  }
  symObject <- if (is.null(symTab)) NULL else symTab$getSymbol(memberName)
  if (recurse) {
    if (inherits(symObject, "symbolNimbleFunction")) {
      return(symObject$nfProc$setupSymTab)
    }
    if (inherits(symObject, "symbolNimbleList")) {
      return(NCinternals(symObject$NCgenerator)$symbolTable)
    } ## can only be known if it was created in setup code
    if (is.null(symObject)) {
      return(NULL)
    } ## will assume to be nimbleList, only kind of nested data structure that could be of unknown type right now
  } else {
    return(symObject)
  }
  stop(paste0("Problem (ii) working through ", deparse(code)), .call = FALSE)
}

symTypeFromSymTab <- function(codeName, symTab, options = character(0)) {
  if (is.language(codeName)) {
    codeName <- as.character(codeName)
  }
  if (length(codeName) > 1) {
    return("NULL")
  }
  class <- class(symTab$symbols[[codeName]])[1]
  if (length(options) == 0) {
    return(class)
  }
  if (!(class %in% options)) {
    return(NULL)
  } ## nimbleList that was not constructed in setup code
  return(class)
}

isSymbolType <- function(symTab, varName, symType) {
  inherits(symTab$symbols[[varName]], symType)
}

matchAndFill.call <- function(def, call) {
  ##   Note re: matchAndFill.call(function(a = 1, ..., b = 2){}, quote(foo(b = 1, 2, 3))): behavior on this is due to match.call
  theseFormals <- formals(def)
  formalNames <- names(theseFormals) # formalArgs are the arguments that are defined, i.e. does NOT include anything that is from the args "..."
  theseFormals <- theseFormals[nchar(theseFormals) > 0]
  matchedCall <- match.call(def, call) # problem with match.call for our needs is it omits formals that were not provided
  missingArgs <- which(!(names(theseFormals) %in% names(matchedCall)))
  for (ind in missingArgs) { ## this puts back in anything omitted, but order may become wrong
    name <- names(theseFormals)[ind]
    matchedCall[[name]] <- (if (is.null(theseFormals[[name]])) list(NULL) else theseFormals[[name]])
  }

  newCall <- matchedCall[1]

  if (is.null(names(matchedCall))) names(matchedCall) <- c("CALL_", rep("", length(matchedCall) - 1)) ## strangely assigning all "" values results in NULL
  indexAdditionalArgs <- which(!(names(matchedCall)[-1] %in% formalNames))

  for (thisArgName in formalNames) { # This is to get the order of the arguments correctly and to insert unmatched arguemnts to ... location if appropriate
    if (thisArgName == "...") {
      for (thisIndex in indexAdditionalArgs) {
        thisName <- names(matchedCall)[thisIndex + 1]
        if (thisName == "") {
          newCall[[length(newCall) + 1]] <- matchedCall[[thisIndex + 1]]
        } else {
          newCall[[thisName]] <- matchedCall[[thisName]]
        }
      }
    } else {
      thisArg <- matchedCall[[thisArgName]]
      if (!is.null(thisArg)) {
        newCall[[thisArgName]] <- thisArg
      }
    }
  }

  return(newCall)
}

## from a$b(), goal is to get symbolObject for a
## from a$b$c(), goal is to get symbolObject for b
matchKeywordCodeMemberFun <- function(code, nfProc) { ## handles cases like a$b(c) as one unit so the member function template for b can be looked up
  dollarSignPart <- code[[1]] ## we already checked that code[[1]][[1]] is '$' before calling this function
  leftSide <- dollarSignPart[[2]] ## could have further recursing needed. at the moment, nimbleFunction list can only appear at the end of nesting (member data are not part of inheritance)
  rightSide <- dollarSignPart[[3]]
  memFunName <- deparse(rightSide)
  nestedLeftSide <- FALSE

  if (memFunName == "new") {
    ## nimbleListGen$new(...) is handled during compilation (see MethodCall_LAT_impl),
    ## which finds the nimbleList generator by scoping and matches the arguments to fields.
    ## Arguments are recursed on by matchKeywords_recurse.
    if (length(leftSide) != 1) stop(paste0("Cannot use a nested nimbleList definition in: ", deparse(code)))
    return(code)
  }

  ## Step 1: Find the symbol object for whatever is on left-hand side of $
  ## This may involve recursion
  ## Only case where the symbol object can be missing (NULL) is nimbleListDef$new() if nimbleListDef if from global env
  if (!is.null(nfProc)) { ## If nfProc is null, we are in an RCfunction and the only valid case is nimbleListDef$new()
    if (length(leftSide) != 1) {
      if (deparse(leftSide[[1]]) == "$") {
        symObj <- getSymObj_recurse(leftSide, nfProc$setupSymTab)
        nestedLeftSide <- TRUE
      } else {
        nfNestedCall <- leftSide[[1]]
        if (length(nfNestedCall) != 1) stop(paste0("Cannot handle this expression: ", deparse(code)))
        if (deparse(nfNestedCall) != "[[") stop(paste0("Cannot handle this expression: ", deparse(code)))
        leftLeftSide <- leftSide[[2]]
        if (length(leftLeftSide) != 1) {
          if (deparse(leftLeftSide[[1]]) == "$") { ## a$b[[i]]$foo()
            symObj <- getSymObj_recurse(leftLeftSide, nfProc$setupSymTab)
            nestedLeftSide <- TRUE
          } else {
            stop("Problem processing something like a$b[[i]]$foo()")
          }
        } else {
          nfListName <- deparse(leftSide[[2]])
          if (nfProc$setupSymTab$symbolExists(nfListName)) { ## look in symbol table
            symObj <- nfProc$setupSymTab$getSymbol(nfListName)
          }
        }
      }
    } else {
      symTab <- nfProc$setupSymTab
      symObj <- symTab$getSymbol(deparse(leftSide))
    }
  } else {
    symTab <- symObj <- NULL
  }

  if (is.null(symObj)) stop("Problem looking up object")

  if (inherits(symObj, "symbolNimbleFunction")) {
    # thisRCfunProc <- symObj$nfProc$RCfunProcs[[memFunName]]
    # if (is.null(thisRCfunProc)) stop(paste0("Cannot handle this expression (member function may not exist): ", deparse(code)), call. = FALSE)
    thisFunctionMatch <-
      nCompiler:::NFinternals(symObj$nfProc$origMethods[[memFunName]])$default_matchDef
    return(matchAndFill.call(thisFunctionMatch, code))
  }
  if (inherits(symObj, "symbolModel")) {
    if (nestedLeftSide) stop("Access to a model cannot be nested.")
    thisFunctionMatch <- matchModelMemberFunctions[[memFunName]]
    if (is.null(thisFunctionMatch)) stop(paste0("Cannot handle this expression (looks like a model with an invalid member function call?): ", deparse(code)))
    return(matchAndFill.call(thisFunctionMatch, code))
  }
  if (inherits(symObj, "symbolNimbleFunctionList")) {
    thisFunctionMatch <-
      nCompiler::NFinternals(symObj$base_nfProc$origMethods[[memFunName]])$default_matchDef
    return(matchAndFill.call(thisFunctionMatch, code))
  }
  stop(paste0("Cannot handle this expression: ", deparse(code)))
}

matchKeywordCode <- function(code, nfProc) {
  callName <- as.character(code[[1]])
  thisFunctionMatch <- matchFunctions[[callName]]
  ## see if this is a member function of an nf object
  if (!is.null(nfProc)) {
    modCallName <- callName
    if (nfProc$setupSymTab$symbolExists(modCallName)) {
      symObj <- nfProc$setupSymTab$getSymbol(modCallName)
      if (inherits(symObj, "symbolMemberFunction")) {
        # thisRCfunProc <- nfProc$RCfunProcs[[modCallName]]
        # if (is.null(thisRCfunProc)) stop(paste0("Cannot handle this expression (looks like a member function but something is wrong): ", deparse(code)), call. = FALSE)
        thisFunctionMatch <- nCompiler::NFinternals(symObj$nFun)$default_matchDef
        return(matchAndFill.call(thisFunctionMatch, code))
      }
    }
  }

  ## see if this is a call to an RCfunction
  if (is.null(thisFunctionMatch)) {
    if (exists(callName)) {
      callObj <- get(callName)
      if (is.rcf(callObj)) {
        thisFunctionMatch <- callObj
      }
    }
  }

  if (!is.null(thisFunctionMatch)) {
    return(matchAndFill.call(thisFunctionMatch, code))
  }
  return(code)
}

matchKeywords_recurse <- function(code, nfProc = NULL) {
  cl <- length(code)
  if (cl == 1) { ## There are no arguments
    if (is.call(code)) {
      if (length(code[[1]]) > 1) {
        if (deparse(code[[1]][[1]]) == "$") {
          code <- matchKeywordCodeMemberFun(code, nfProc)
        } else {
          code[[1]] <- matchKeywords_recurse(code[[1]], nfProc)
        } ## recurse on the "a$b" part of a$b() (or the "a(b)" part of a(b)()), etc
      } else {
        code <- matchKeywordCode(code, nfProc)
      }
    }
    return(code)
  }
  if (length(code[[1]]) == 1) { ## a simple call like a(b,c), not a$b(c)
    code <- matchKeywordCode(code, nfProc)
  }

  if (is.call(code)) {
    if (length(code[[1]]) > 1) {
      if (deparse(code[[1]][[1]]) == "$") {
        code <- matchKeywordCodeMemberFun(code, nfProc)
      } ## handle a$b(c) as one unit
      else {
        code[[1]] <- matchKeywords_recurse(code[[1]], nfProc)
      } ## handle "a(b)" part of a(b)(c), which is probably *never* triggered
    }
    if (cl >= 2) { ## recurse through arguments
      for (i in 2:cl) {
        code[[i]] <- matchKeywords_recurse(code[[i]], nfProc)
      }
    }
  }
  return(code)
}


makeSingleIndexAccessExpr <- function(newName, newNameExpr) {
  codeNames <- makeSingleIndexAccessCodeNames(newName)
  subList <- lapply(codeNames, as.name)
  ans <- substitute(name[MflatIndex], c(list(name = newNameExpr), subList))
  ans
}

## want map(name, nDim, offset, sizelist, stridelist)
## this is a unique case, where sizelist and stridelist are just lists
## stuck in there
makeMapAccessExpr <- function(newName, newNameExpr, nDim) { ## newNameExpr not used any more!
  codeNames <- makeMapSetupCodeNames(newName)
  subList <- lapply(codeNames, as.name)
  if (nDim == 0) { ## not sure this can happen
    sizeExprList <- strideExprList <- list()
  }
  if (nDim == 1) {
    sizeExprList <- list(substitute(Msizes, subList))
    strideExprList <- list(substitute(Mstrides, subList))
  }
  if (nDim >= 2) {
    sizeExprList <- rep(list(substitute(Msizes[1], subList)), nDim)
    for (i in 1:nDim) sizeExprList[[i]][[3]] <- i
    strideExprList <- rep(list(substitute(Mstrides[1], subList)), nDim)
    for (i in 1:nDim) strideExprList[[i]][[3]] <- i
  }
  ans <- substitute(
    map(name, nDim, Moffset, sizes, strides),
    c(subList, list(nDim = nDim, name = newName, sizes = sizeExprList, strides = strideExprList))
  )
  ans
}

## steps here are similar to makeMapExprFromBrackets, but that uses exprClasses

varAndIndices2mapParts <- function(varAndIndices, sizes, nDim) {
  indices <- varAndIndices$indices
  ## put together offsetExpr, sizeExprs, strideExprs
  ## need sizes to get strides
  if (length(sizes) == 0) sizes <- 1
  if (nDim > 0 & length(indices) == 0) {
    blockBool <- rep(TRUE, nDim)
    firstIndexRexprs <- rep(list(1), nDim)
    targetSizes <- sizes
  } else {
    nDim <- length(indices) ## may be redundant/moot
    firstIndexRexprs <- vector("list", nDim)
    targetSizes <- integer(nDim)
    blockBool <- rep(FALSE, nDim)
    for (i in seq_along(indices)) {
      if (is_blank(indices[[i]])) {
        blockBool[i] <- TRUE
        firstIndexRexprs[[i]] <- 1
        targetSizes[i] <- sizes[i]
      } else if (is.numeric(indices[[i]])) {
        firstIndexRexprs[[i]] <- indices[[i]]
      } else {
        ## better be :
        if (indices[[i]][[1]] != ":") stop("error, expecting : here")
        blockBool[i] <- TRUE
        firstIndexRexprs[[i]] <- indices[[i]][[2]]
        targetSizes[i] <- indices[[i]][[3]] - indices[[i]][[2]] + 1
      }
    }
  }
  strides <- c(1, cumprod(sizes[-length(sizes)]))
  sourceStrideRexprs <- as.list(strides)
  targetOffsetRexpr <- makeOffsetRexpr(firstIndexRexprs, sourceStrideRexprs)
  targetStrides <- strides[blockBool]
  targetSizes <- targetSizes[blockBool]
  list(
    offset = eval(targetOffsetRexpr),
    sizes = targetSizes,
    strides = targetStrides
  )
}


varAndIndices2flatIndex <- function(varAndIndices, varInfo) {
  if (length(varInfo$maxs) == 0) {
    return(1)
  } ## A -1 is done automatically, later, so here we should stay in R's 1-based indexing
  sizes <- varInfo$maxs
  strides <- c(1, cumprod(sizes[-length(sizes)]))
  flatIndex <- 1 + sum((unlist(varAndIndices$indices) - 1) * strides)
  flatIndex
}


makeMapSetupCodeNames <- function(baseName) {
  list(
    Mstrides = paste0(baseName, "_strides"),
    Msizes = paste0(baseName, "_sizes"),
    Moffset = paste0(baseName, "_offset")
  )
}


makeSingleIndexAccessCodeNames <- function(baseName) {
  list(MflatIndex = paste0(baseName, "_flatIndex"))
}

handleScaleAndRateForGamma <- function(code) {
  ## also handles core R dexp, as well as ddexp, and dinvgamma
  scaleArg <- code$scale
  rateArg <- code$rate
  if (is.null(scaleArg) && is.null(rateArg)) stop("neither scale nor rate defined in dgamma, invgamma, dexp, or ddexp")
  codeName <- deparse(code[[1]])
  dist <- substring(codeName, 2, nchar(codeName))
  if (dist == "invgamma" || dist == "sqrtinvgamma") { ## For [drpq]invgamma
    if (is.null(rateArg)) {
      rateArg <- substitute(1.0 / (A), list(A = code$scale))
      code$scale <- rateArg
      names(code)[which(names(code) == "scale")] <- "rate" # to preserve correct order
    }
    code$scale <- NULL
  } else if (dist == "dexp") { ## This is for [drpq]dexp
    ## The logic here is trickier.  scale has a default value and is canonical (what is needed for C).
    ## If rate was provided, then by the time we are here, matchFunctions has been used (matchAndFill.call),
    ## so there will also be a scale, since it has a default
    setScaleArg <- FALSE
    if (is.null(scaleArg)) setScaleArg <- TRUE ## scale is not expected to be null ever (see previous comment), but this is defensive.
    if (!is.null(scaleArg) & !is.null(rateArg)) setScaleArg <- TRUE ## Both are there, so set scale from the provided rate
    if (setScaleArg) {
      code$scale <- NULL
      scaleArg <- substitute(1.0 / (A), list(A = code$rate))
      code$rate <- scaleArg
      names(code)[which(names(code) == "rate")] <- "scale" # to preserve correct order
    }
    code$rate <- NULL
  } else { # dgamma
    if (is.null(scaleArg)) {
      scaleArg <- substitute(1.0 / (A), list(A = code$rate))
      code$rate <- scaleArg
      names(code)[which(names(code) == "rate")] <- "scale" # to preserve correct order
    }
    code$rate <- NULL
  }
  return(code)
}

handleScaleAndRateForExpNimble <- function(code) {
  scaleArg <- code$scale
  rateArg <- code$rate
  if (is.null(scaleArg) && is.null(rateArg)) stop("neither scale nor rate defined in dexp_nimble")
  if (is.null(rateArg)) {
    rateArg <- substitute(1.0 / (A), list(A = code$scale))
    code$scale <- rateArg
    names(code)[which(names(code) == "scale")] <- "rate" # to preserve correct order
  }
  code$scale <- NULL
  return(code)
}

## wrtNodes are nodes with respect to which derivatives will be taken
##     (i.e. denominator of dy/dx).  wrtNodes may or may not be part of
##     calcNodes
## extraInputNodes are nodes needed in calculation of derivatives but
##     are not wrtNodes.  They include two categories: (i) parents of
##     any calcNodes that are not themselves calcNodes or wrtNodes;
##     (ii) any stochastic calcNodes, because the node values are needed.
##     However, stochastic calcNodes that are in constantNodes are not
##     included in extraInputNodes.
## constantNodes are nodes that are assumed to be constant for all
##     derivative calls throughout the life of the nimbleFunction.
##     They will be baked in to the CppAD tape and cannot then be changed.
##     They will typically be model data.
## modelOutputNodes are nodes whose values are calculated as part of the
##     tape "forward-zero" stage (value calculation) and need to be stored
##     in the model.  It appears more efficient to copy them in to the model
##     than to use the regular model$calculate() itself.
##     modelOutputNodes will include all deterministic nodes in calcNodes
##     as well as the logProb_ node for any stochastic nodes in calcNodes.
## calcNodes is the same as calcNodes for model$calculate(calcNodes).  It is
##     the ordered sequence of nodes to be calculated
nimDerivsInfoClass_init_impl <- function(
  .self,
  wrtNodes,
  calcNodes,
  model
) {
  .self$model <- model

  wrtNodeComps <- model$expandNodeNames(wrtNodes, returnScalarComponents = TRUE)
  wrtNodesAccessor <- modelVariableAccessorVector(model,
    wrtNodeComps,
    logProb = FALSE
  )
  .self$wrtMapInfo <- makeMapInfoFromAccessorVectorFaster(wrtNodesAccessor)

  # See comment in makeModelDerivsInfo for discussion of nodes versus components.
  calcNodes <- model$expandNodeNames(calcNodes)
  derivsInfo <- makeModelDerivsInfo_impl(model,
    wrtNodeComps,
    calcNodes,
    dataAsConstantNodes = TRUE
  )
  constantNodes <- derivsInfo$constantNodes
  updateNodes <- derivsInfo$updateNodes

  extraInputNodesAccessor <- modelVariableAccessorVector(model,
    updateNodes,
    logProb = FALSE
  )
  .self$extraInputMapInfo <-
    makeMapInfoFromAccessorVectorFaster(extraInputNodesAccessor)

  constantNodesAccessor <- modelVariableAccessorVector(model,
    constantNodes,
    logProb = FALSE
  )
  .self$constantMapInfo <- makeMapInfoFromAccessorVectorFaster(constantNodesAccessor)


  ## output nodes: deterministic nodes in calcNodes plus logProb nodes
  ##   but not the actual data nodes.

  modelOutputNodes <- makeOutputNodes(model, calcNodes)

  modelOutputNodesAccessor <- modelVariableAccessorVector(model,
    modelOutputNodes,
    logProb = FALSE
  )
  .self$modelOutputMapInfo <-
    makeMapInfoFromAccessorVectorFaster(modelOutputNodesAccessor)
  NULL
}

makeOutputNodes <- function(model,
                            calcNodes) {
  ## Need to do `isDeterm` on nodes, not node components (issue 1431).
  calcNodes <- model$expandNodeNames(calcNodes) # Ensure includes all encompassing nodes.
  logProbCalcNodeNames <- model$modelDef$nodeName2LogProbName(calcNodes)
  isDetermCalcNodes <- model$isDeterm(calcNodes, nodesAlreadyExpanded = TRUE)
  modelOutputNodes <- c(
    model$expandNodeNames(calcNodes[isDetermCalcNodes], returnScalarComponents = TRUE),
    logProbCalcNodeNames
  )
  modelOutputNodes
}

nimDerivsInfoClass_output_init_impl <- function(.self,
                                                calcNodes,
                                                model) {
  .self$model <- model
  wrtNodesAccessor <- modelVariableAccessorVector(model,
    character(),
    logProb = FALSE
  )
  .self$wrtMapInfo <- makeMapInfoFromAccessorVectorFaster(wrtNodesAccessor)

  constantNodesAccessor <- modelVariableAccessorVector(model,
    character(),
    logProb = FALSE
  )
  .self$constantMapInfo <- makeMapInfoFromAccessorVectorFaster(constantNodesAccessor)

  extraInputNodesAccessor <- modelVariableAccessorVector(model,
    character(),
    logProb = FALSE
  )
  .self$extraInputMapInfo <-
    makeMapInfoFromAccessorVectorFaster(extraInputNodesAccessor)

  modelOutputNodes <- makeOutputNodes(model, calcNodes)
  modelOutputNodesAccessor <- modelVariableAccessorVector(model,
    modelOutputNodes,
    logProb = FALSE
  )
  .self$modelOutputMapInfo <-
    makeMapInfoFromAccessorVectorFaster(modelOutputNodesAccessor)

  NULL
}

#' Information on model structure used for derivatives
#'
#' Inspect structure of a nimble model to determine nodes needed as "update"
#' and/or "constant" entries in usage of nimDerivs. This will typically be used
#' in the setup code of a nimbleFunction.
#'
#' @param model a nimble model object, such as returned from \code{nimbleModel}.
#' @param wrtNodes a character vector of node names in the model with respect to
#'   which derivatives will be taken through a call to \code{nimDerivs} (same as
#'   \code{derivs}).
#' @param calcNodes a character vector of node names in the model that will be
#'   used in \code{model$calculate(calcNodes)} while derivatives are being
#'   recorded.
#' @param dataAsConstantNodes logical indicating whether data nodes in the model
#'   should automatically be treated as "constant" entries (TRUE) or "update"
#'   entries (FALSE). Defaults to TRUE.
#'
#' @details In the compilable parts of a \code{nimbleFunction} (i.e. \code{run}
#'   or other method code, not \code{setup} code), a call like
#'   \code{nimDerivs(foo(x), ...)} records derivatives of \code{foo(x)}. If
#'   \code{foo} contains any calls to \code{model$calculate(calcNodes)}, it may
#'   be necessary to provide auxiliary information about the model in further
#'   arguments to \code{nimDerivs}, specifically the \code{model},
#'   \code{updateNodes} and \code{constantNodes} arguments.
#'   `makeModelDerivsInfo` is a utility to set up that information for typical
#'   use cases. It returns a list with elements \code{updateNodes} and
#'   \code{constantNodes} to be passed as arguments of the same name to
#'   \code{nimDerivs} (along with passing the \code{model} as the \code{model}
#'   argument).
#'
#' The reason auxiliary information is needed is that recording of derivatives
#' uses a different model than for regular calculations. Together,
#' \code{updateNodes} and \code{constantNodes} should contain all nodes whose
#' values are needed for the model calculations being recorded and that are not
#' part of \code{wrtNodes}. These may include parents of nodes that are in
#' \code{calcNodes} but are not themselves in \code{calcNodes}, as well as the
#' values of stochastic nodes in \code{calcNodes}, which are needed to calculate
#' the corresponding log probabilities. \code{updateNodes} will have their
#' values updated from the regular model every time that recorded derivative
#' calculations are used. \code{constantNodes} will not be updated every time,
#' which means their values will be permanently fixed either the first time the
#' call to `nimDerivs` is invoked or on any subsequent call that has
#' \code{reset=TRUE}. Use of \code{constantNodes} can be slightly more
#' efficient, but one must be careful to be aware that values will not be
#' updated unless \code{reset=TRUE}. See the automatic differentiation section
#' of the User Manual for more information.
#'
#' In the above explanation, care must be taken to understand what should be
#' included in \code{wrtNodes}. In a typical use case, some arguments to
#' \code{foo} are put into the model using \code{values(model, nodes) <-
#' some_foo_arguments}. Next there is typically a call to
#' \code{model$calculate(calcNodes)}. Here the \code{nodes} are considered
#' "with-respect-to" nodes because derivative tracking will follow the arguments
#' of \code{foo}, including when they are put into a model and hence used in
#' \code{model$calculate}. Therefore these \code{nodes} should be the
#' \code{wrtNodes} for \code{makeModelDerivsInfo}.
#'
#' @return A list with elements \code{updateNodes} and \code{constantNodes}.
#'   These shouls be provided as the same-named arguments to \code{nimDerivs}
#'   (same as \code{derivs}).
#'
#' When using double-taping of derivatives (i.e. \code{foo} contains another
#' call to \code{nimDerivs}), both calls to \code{nimDerivs} should include the
#' \code{model}, \code{updateNodes}, and \code{constantNodes} arguments.
#'
#' @export
makeModelDerivsInfo <- function(model,
                                wrtNodes,
                                calcNodes,
                                dataAsConstantNodes = TRUE) {
  wrtNodeComps <- model$expandNodeNames(wrtNodes, returnScalarComponents = TRUE)
  # This ensures that elements of a non-scalar node become the entire non-scalar node.
  calcNodes <- model$expandNodeNames(calcNodes)
  makeModelDerivsInfo_impl(
    model,
    wrtNodeComps,
    calcNodes,
    dataAsConstantNodes
  )
}

getImmediateParentNodes <- function(nodes, model) {
  ## adapted from BUGS_modelDef creation of edgesFrom2To
  maps <- model$modelDef$maps
  maxNodeID <- length(maps$vertexID_2_nodeID) ## should be same as length(maps$nodeNames)
  edgesLevels <- if (maxNodeID > 0) 1:maxNodeID else numeric(0)
  fedgesTo <- factor(maps$edgesTo, levels = edgesLevels) ## setting levels ensures blanks inserted into the splits correctly
  edgesTo2From <- split(maps$edgesFrom, fedgesTo)
  nodeIDs <- model$expandNodeNames(nodes, returnType = "ids")
  fromIDs <- sort(unique(unlist(edgesTo2From[nodeIDs])))
  fromNodes <- maps$graphID_2_nodeName[fromIDs]
  ## See Issue 1151. For "unusual" kinds of splitting, we can encounter a name with "%.s%"
  ## which means we need to extract the disjoint set of element names it includes
  boolSplit <- grepl("\\%\\.s\\%", fromNodes)
  if (any(boolSplit)) {
    iSplit <- which(boolSplit)
    graphIDsplit <- fromIDs[iSplit]
    fixedSplitNodes <- unlist(lapply(graphIDsplit, function(i) maps$elementNames[which(maps$elementID_2_vertexID == i)]))
    fromNodes <- unique(c(fromNodes[!boolSplit], fixedSplitNodes))
  }
  fromNodes
}

makeModelDerivsInfo_impl <- function(model,
                                     wrtNodeComps,
                                     calcNodes,
                                     dataAsConstantNodes = TRUE) {
  ## Gymnastics to convert to actual nodes for computational efficiency are needed because `setdiff` needs to
  ## operate on node components because `wrt` is inherently in terms of components not nodes.
  calcNodeComps <- model$expandNodeNames(calcNodes, returnScalarComponents = TRUE)
  nonWrtCalcNodeComps <- setdiff(calcNodeComps, wrtNodeComps)

  nonWrtCalcNodes <- model$expandNodeNames(nonWrtCalcNodeComps) # Nodes here. Can be costly for large multivar nodes (say 3 sec. for a 1m-element node).
  nonWrtStochCalcNodes <- nonWrtCalcNodes[model$isStoch(nonWrtCalcNodes,
    nodesAlreadyExpanded = TRUE
  )] # Run `isStoch` on nodes not components (issue #1431).

  ## Do next steps with nodes as otherwise can be inefficient when `parentNodes` has many components.
  parentNodes <- model$expandNodeNames(getImmediateParentNodes(calcNodes, model))

  wrtNodes <- model$expandNodeNames(wrtNodeComps)
  allWrtComps <- model$expandNodeNames(wrtNodes, returnScalarComponents = TRUE)
  if (identical(wrtNodeComps, allWrtComps)) {
    ## wrt consists of full nodes for computational efficiency.
    ## If original wrtNodeComps has components, then this `setdiff` could incorrectly
    ## exclude the components of the `wrtNodes` not in `wrtNodeComps` from `parentNodes`,
    ## so we need the other branch here.
    usingNodes <- TRUE
    neededParentNodes <- setdiff(parentNodes, c(wrtNodes, nonWrtCalcNodes))
    extraInputNodes <- c(neededParentNodes, nonWrtStochCalcNodes)
  } else {
    ## `expandNodeNames` can be costly, so only use this branch if necessary.
    usingNodes <- FALSE
    parentNodeComps <- model$expandNodeNames(parentNodes, returnScalarComponents = TRUE)
    neededParentNodeComps <- setdiff(parentNodeComps, c(wrtNodeComps, nonWrtCalcNodeComps))
    extraInputNodes <- model$expandNodeNames(c(neededParentNodeComps, nonWrtStochCalcNodes))
  }

  constantNodes <- character()
  if (dataAsConstantNodes) {
    boolData <- model$isData(extraInputNodes)
    ## "wrt" components could have crept in when initializing `extraInputNodes` based on nodes.
    if (usingNodes) { # Screen using nodes for efficiency, then get components.
      constantNodes <- setdiff(extraInputNodes[boolData], wrtNodes)
      extraInputNodes <- setdiff(extraInputNodes[!boolData], wrtNodes)
      extraInputNodeComps <- model$expandNodeNames(extraInputNodes, returnScalarComponents = TRUE, sort = TRUE)
      constantNodeComps <- model$expandNodeNames(constantNodes, returnScalarComponents = TRUE, sort = TRUE)
    } else { # Screen using components.
      constantNodeComps <- model$expandNodeNames(extraInputNodes[boolData], returnScalarComponents = TRUE, sort = TRUE)
      extraInputNodeComps <- model$expandNodeNames(extraInputNodes[!boolData], returnScalarComponents = TRUE, sort = TRUE)
      extraInputNodeComps <- setdiff(extraInputNodeComps, wrtNodeComps)
      constantNodeComps <- setdiff(constantNodeComps, wrtNodeComps)
    }
  } else {
    extraInputNodeComps <- setdiff(model$expandNodeNames(extraInputNodes, returnScalarComponents = TRUE, sort = TRUE), wrtNodeComps)
    constantNodeComps <- character()
  }
  list(
    updateNodes = extraInputNodeComps,
    constantNodes = constantNodeComps
  )
}

nimDerivsInfoClass_update_init_impl <- function(.self,
                                                updateNodes = NULL,
                                                constantNodes = NULL,
                                                model) {
  if (is.null(updateNodes)) updateNodes <- character()
  if (is.null(constantNodes)) constantNodes <- character()

  .self$model <- model
  wrtNodesAccessor <- modelVariableAccessorVector(model,
    character(),
    logProb = FALSE
  )
  .self$wrtMapInfo <- makeMapInfoFromAccessorVectorFaster(wrtNodesAccessor)

  constantNodesAccessor <- modelVariableAccessorVector(model,
    constantNodes,
    logProb = FALSE
  )
  .self$constantMapInfo <- makeMapInfoFromAccessorVectorFaster(constantNodesAccessor)

  extraInputNodesAccessor <- modelVariableAccessorVector(model,
    updateNodes,
    logProb = FALSE
  )
  .self$extraInputMapInfo <-
    makeMapInfoFromAccessorVectorFaster(extraInputNodesAccessor)

  modelOutputNodesAccessor <- modelVariableAccessorVector(model,
    character(),
    logProb = FALSE
  )
  .self$modelOutputMapInfo <-
    makeMapInfoFromAccessorVectorFaster(modelOutputNodesAccessor)

  NULL
}

nimDerivsInfoClass <- setRefClass(
  "nimDerivsInfoClass",
  fields = list(
    wrtMapInfo = "ANY",
    extraInputMapInfo = "ANY",
    modelOutputMapInfo = "ANY",
    constantMapInfo = "ANY",
    model = "ANY"
  ),
  methods = list(
    initialize = function(wrtNodes = NULL,
                          calcNodes = NULL,
                          updateNodes = NULL,
                          constantNodes = NULL,
                          thisModel = NULL,
                          case = "nimDerivsCalculate",
                          ...) {
      if (!isTRUE(thisModel$modelDef$buildDerivs)) {
        stop(paste0(
          "To use automatic differentiation involving model calculations,\n",
          "include 'buildDerivs = TRUE' in the call to 'nimbleModel' or set\n",
          "'nimbleOptions(buildModelDerivs = TRUE)' before calling 'nimbleModel'."
        ), call. = FALSE)
      }
      switch(case,
        nimDerivsCalculate = nimDerivsInfoClass_init_impl(
          .self = .self,
          wrtNodes = wrtNodes,
          calcNodes = calcNodes,
          model = thisModel
        ),
        updateOnly = nimDerivsInfoClass_update_init_impl(
          .self = .self,
          updateNodes = updateNodes,
          constantNodes = constantNodes,
          model = thisModel
        ),
        outputOnly = nimDerivsInfoClass_output_init_impl(
          .self = .self,
          calcNodes = calcNodes,
          model = thisModel
        )
      )
    }
  )
)
