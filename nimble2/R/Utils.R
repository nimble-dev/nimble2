# getVarAndIndices was replaced by nimbleModel::getVarIndsInfo for model[[v]].
# It is kept here, commented out, for reference.
# getVarAndIndices <- function(code) {
#   if (is.character(code)) code <- parse(text = code, keep.source = FALSE)[[1]]
#   if (length(code) > 1) {
#     if (code[[1]] == "[") {
#       varName <- code[[2]]
#       indices <- as.list(code[-c(1, 2)])
#     } else {
#       stop(paste("Error:", deparse(code), "is a malformed node label."))
#     }
#   } else {
#     varName <- code
#     indices <- list()
#   }
#   list(varName = varName, indices = indices)
# }

determineNdimsFromNfproc <- function(modelExpr, varOrNodeExpr, nfProc) {
  allNDims <- lapply(nfProc$instances, function(x) {
    model <- eval(modelExpr, envir = x)
    if (length(varOrNodeExpr) > 1) {
      stop("One must request a node from a model using syntax like `model[[node]]` and not syntax such as `model[[nodes[i]]]`. For the latter case use `values()` instead.")
    }
    if (!exists(as.character(varOrNodeExpr), x, inherits = FALSE)) {
      stop(paste0("Problem accessing node or variable ", deparse(varOrNodeExpr), "."), call. = FALSE)
    }
    lab <- eval(varOrNodeExpr, envir = x)
    # A varRange/nodeRange is an R6 object (an environment), so length() is not the number of nodes.
    if (!inherits(lab, "varRangeClass") && length(lab) != 1) {
      stop(
        paste0(
          "Length of ",
          deparse(varOrNodeExpr),
          " requested from ",
          deparse(modelExpr),
          " using '[[' is ",
          length(lab),
          ". It must be 1."
        ),
        call. = FALSE
      )
    }
    nimbleModel::getVarIndsInfo(lab, model)$nDim
  })
  return(allNDims)
}

# Named arguments of model[[v, as = T]] and model[[v, flex = TRUE]].
# Returns list(as = <T expression or NULL>, flex = <TRUE, FALSE or NULL if not given>).
modelDoubleBracketArgs <- function(code) {
  extra <- as.list(code)[-(1:3)]
  ans <- list(as = NULL, flex = NULL)
  if (!length(extra)) {
    return(ans)
  }
  argNames <- names(extra)
  if (is.null(argNames) || any(argNames == "") || !all(argNames %in% c("as", "flex"))) {
    stop("In ", deparse(code), ": the only arguments allowed after the variable or node in ",
      "model[[...]] are `as` and `flex`, and they must be named.",
      call. = FALSE
    )
  }
  if ("flex" %in% argNames) {
    flex <- extra[["flex"]]
    if (!(is.logical(flex) && length(flex) == 1 && !is.na(flex))) {
      stop("In ", deparse(code), ": `flex` must be TRUE or FALSE.", call. = FALSE)
    }
    ans$flex <- flex
  }
  if ("as" %in% argNames) {
    if (isFALSE(ans$flex)) {
      stop("In ", deparse(code), ": `as` cannot be used with flex = FALSE (`as` implies flex = TRUE).",
        call. = FALSE
      )
    }
    ans$as <- extra[["as"]]
  }
  ans
}

# Checks for model[[v, flex = TRUE]] (without `as`), which is passed through to nCompiler's
# obj[[name]]. That looks up a whole variable by name at run time, so v may be a run-time
# value, but it must be a name with no indexing. A literal v, or a setup variable v, is
# checked here; other v (e.g. a run-time argument) can only be checked at run time.
checkFlexPassThroughNode <- function(nodeArg, code, nfProc) {
  flexError <- function(what) {
    stop("In ", deparse(code), ": model[[v, flex = TRUE]] needs v to be a variable name with no ",
      "indexing, but ", what, ". For a block, use model[[v, as = T]].",
      call. = FALSE
    )
  }
  checkValue <- function(v, what) {
    if (inherits(v, "varRangeClass")) flexError(paste0(what, " is a varRange"))
    if (is.character(v)) {
      if (length(v) != 1) flexError(paste0(what, " has length ", length(v)))
      if (grepl("[", v, fixed = TRUE)) flexError(paste0(what, " is \"", v, "\""))
    }
  }
  if (is.character(nodeArg)) {
    checkValue(nodeArg, "it")
  } else if (is.name(nodeArg)) {
    nodeName <- as.character(nodeArg)
    for (inst in nfProc$instances) {
      if (exists(nodeName, envir = inst, inherits = FALSE)) {
        checkValue(get(nodeName, envir = inst, inherits = FALSE), paste0("setup variable `", nodeName, "`"))
      }
    }
  }
  invisible(NULL)
}

# The number of dimensions of the type T in model[[v, as = T]].
# Model variables are double, and the result is a view into one, so T must be double.
modelDoubleBracketAsNDim <- function(asExpr, code) {
  sym <- try(eval(substitute(nCompiler:::type2symbol(T), list(T = asExpr))), silent = TRUE)
  if (inherits(sym, "try-error")) {
    stop("In ", deparse(code), ": could not interpret `as = ", deparse(asExpr), "` as a type.",
      call. = FALSE
    )
  }
  if (!identical(sym$type, "double")) {
    stop("In ", deparse(code), ": `as` must be a double type (such as double(1)), since model ",
      "variables are double. For another type, use nAs() on the result.",
      call. = FALSE
    )
  }
  sym$nDim
}

# For model[[v, as = T]] with a scalar T: check that the block given by `info` (from
# nimbleModel::getVarIndsInfo) has one element and return one R index per dimension of the
# variable, as make_scalarPtr_from_var_inds needs. A range of one (3:3) or a blank index of
# a dimension of size 1 is allowed.
varIndsInfoToScalarInds <- function(info, model) {
  varInfo <- model$modelDef$varInfo[[info$varName]]
  maxs <- varInfo$maxs
  inds <- info$inds
  if (!nrow(inds)) inds <- matrix(NA_integer_, nrow = length(maxs), ncol = 2)
  start <- inds[, 1]
  stop_ <- inds[, 2]
  blank <- is.na(start)
  single <- !blank & is.na(stop_)
  extents <- ifelse(blank, maxs, ifelse(single, 1L, stop_ - start + 1L))
  if (any(extents != 1)) {
    stop("model[[v, as = T]] with a scalar type T needs a block with one element, but `",
      info$varName, "` with these indices has extents ", paste(extents, collapse = ", "), ".",
      call. = FALSE
    )
  }
  as.integer(ifelse(blank, 1L, start))
}

#' @export
setNimType <- function(x, value) {
  attr(x, "nimble_type") <- value
  x
}

is.nlGenerator <- function(x, inputIsName = FALSE, where = -1) {
  if (inputIsName) {
    x <- get(x, pos = where)
  }
  if (!nCompiler:::isNCgenerator(x)) {
    return(FALSE)
  }
  if (!grepl("nimbleListBase_nClass", deparse(x$inherit))) {
    return(FALSE)
  }
  TRUE
}
