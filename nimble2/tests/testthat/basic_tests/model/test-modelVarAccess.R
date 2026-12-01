# library(nimble2)

nimbleOptions(enableDerivs = FALSE)

nCompiler::nOptions(pause_after_writing_files = FALSE)

test_that("model[[node]] when node is a (possibly indexed) scalar works", {
  set.seed(1)
  code <- quote({
    tau ~ dunif(0, 100)
    mu ~ dnorm(0, 1)
    for (i in 1:5) {
      y[i] ~ dnorm(mu, var = tau)
    }
    for (i in 1:5) {
      for (j in 1:5) {
        z[i, j] ~ dnorm(mu, var = tau)
      }
    }
  })

  inits <- list(
    tau = 25, mu = 0.1,
    z = matrix(rnorm(25), nrow = 5)
  )
  data <- list(y = rnorm(5))

  mclass <- nimbleModel::nimbleModel(code, inits = inits, data = data, returnClass = TRUE)
  m <- mclass$new()

  foo <- nimbleFunction(
    setup = function(m_, node) {},
    run = function() {
      ans <- m_[[node]]
      m_[[node]] <<- ans + 1
      return(ans)
      returnType(double())
    },
    check = FALSE
  )
  obj <- foo(m, "y[2]")
  obj2 <- foo(m, "z[3, 2]")
  obj3 <- foo(m, "mu")

  comp <- compileNimble(obj, obj2, obj3, m)
  y2 <- m$y[2]
  z32 <- m$z[3, 2]
  mu <- m$mu
  expect_equal(comp$obj$run(), y2)
  expect_equal(nCompiler::value(comp$m, "y")[2], y2 + 1)
  expect_equal(comp$obj2$run(), z32)
  expect_equal(nCompiler::value(comp$m, "z")[3, 2], z32 + 1)
  expect_equal(comp$obj3$run(), mu)
  expect_equal(nCompiler::value(comp$m, "mu"), mu + 1)

  rm(comp)
  gc()
})

# library(nimble2)
nimbleOptions(enableDerivs = FALSE)
nCompiler::nOptions(pause_after_writing_files = FALSE)
BROWSE_COMPILE_NIMBLE <- FALSE

test_that("model[[node]] when node is non-scalar", {
  set.seed(1)
  code <- quote({
    tau ~ dunif(0, 100)
    mu ~ dnorm(0, 1)
    for (i in 1:5) {
      y[i] ~ dnorm(mu, var = tau)
    }
    for (i in 1:5) {
      for (j in 1:5) {
        z[i, j] ~ dnorm(mu, var = tau)
      }
    }
  })

  inits <- list(
    tau = 25, mu = 0.1,
    z = matrix(rnorm(25), nrow = 5)
  )
  data <- list(y = rnorm(5))

  mclass <- nimbleModel::nimbleModel(code, inits = inits, data = data, returnClass = TRUE)
  m <- mclass$new()

  foo <- nimbleFunction(
    setup = function(m_, node) {},
    run = function() {
      ans <- m_[[node]]
      m_[[node]] <<- ans + 1
      return(ans)
      returnType(double(1))
    },
    check = FALSE
  )
  obj <- foo(m, "y")
  obj2 <- foo(m, "y[2:4]")
  obj3 <- foo(m, "z[1,]")
  obj4 <- foo(m, "z[,2]")
  obj5 <- foo(m, "z[2:4, 2]")
  obj6 <- foo(m, "z[3, 1:3]")

  comp <- compileNimble(obj, obj2, obj3, obj4, obj5, obj6, m)
  y <- m$y
  z <- m$z
  expect_equal(comp$obj$run(), y)
  expect_equal(nCompiler::value(comp$m, "y"), y + 1)
  y <- nCompiler::value(comp$m, "y")
  expect_equal(comp$obj2$run(), y[2:4])
  expect_equal(nCompiler::value(comp$m, "y"), y + c(0, 1, 1, 1, 0))

  expect_equal(comp$obj3$run(), z[1, ])
  zAdd <- z
  zAdd[, ] <- 0
  zAdd[1, ] <- 1
  expect_equal(nCompiler::value(comp$m, "z"), z + zAdd)

  z <- nCompiler::value(comp$m, "z")
  expect_equal(comp$obj4$run(), z[, 2])
  zAdd[, ] <- 0
  zAdd[, 2] <- 1
  expect_equal(nCompiler::value(comp$m, "z"), z + zAdd)

  z <- nCompiler::value(comp$m, "z")
  expect_equal(comp$obj5$run(), z[2:4, 2])
  zAdd[, ] <- 0
  zAdd[2:4, 2] <- 1
  expect_equal(nCompiler::value(comp$m, "z"), z + zAdd)

  z <- nCompiler::value(comp$m, "z")
  expect_equal(comp$obj6$run(), z[3, 1:3])
  zAdd[, ] <- 0
  zAdd[3, 1:3] <- 1
  expect_equal(nCompiler::value(comp$m, "z"), z + zAdd)

  rm(comp)
  gc()
})

# library(nimble2)
nimbleOptions(enableDerivs = FALSE)
nCompiler::nOptions(pause_after_writing_files = FALSE)
BROWSE_COMPILE_NIMBLE <- FALSE

test_that("model[[node]] works when node is non-scalar", {
  set.seed(1)
  code <- quote({
    tau ~ dunif(0, 100)
    mu ~ dnorm(0, 1)
    for (i in 1:5) {
      y[i] ~ dnorm(mu, var = tau)
    }
    for (i in 1:5) {
      for (j in 1:5) {
        z[i, j] ~ dnorm(mu, var = tau)
      }
    }
  })

  inits <- list(
    tau = 25, mu = 0.1,
    z = matrix(rnorm(25), nrow = 5)
  )
  data <- list(y = rnorm(5))

  mclass <- nimbleModel::nimbleModel(code, inits = inits, data = data, returnClass = TRUE)
  m <- mclass$new()

  foo <- nimbleFunction(
    setup = function(m_) {},
    methods = list(
      foo = function() {
        ans <- m_[["y"]]
        m_[["y"]] <<- ans + 1
        return(ans)
        returnType(double(1))
      },
      foo2 = function() {
        ans <- m_[["z[1,]"]]
        m_[["z[,1]"]] <<- ans + 1
        return(ans)
        returnType(double(1))
      },
      foo3 = function() {
        ans <- m_[["mu"]]
        m_[["mu"]] <<- ans + 1
        return(ans)
        returnType(double(0))
      }
    ),
    check = FALSE
  )
  obj <- foo(m)

  comp <- compileNimble(obj, m)
  y <- m$y
  z <- m$z
  mu <- m$mu
  expect_equal(comp$obj$foo(), y)
  expect_equal(nCompiler::value(comp$m, "y"), y + 1)
  y <- nCompiler::value(comp$m, "y")

  expect_equal(comp$obj$foo2(), z[1, ])
  zCheck <- z
  zCheck[, 1] <- zCheck[1, ] + 1
  expect_equal(nCompiler::value(comp$m, "z"), zCheck)

  expect_equal(comp$obj$foo3(), mu)
  expect_equal(nCompiler::value(comp$m, "mu"), mu + 1)

  rm(comp)
  gc()
})

test_that("model[[node]] works when node is a varRange", {
  set.seed(1)
  code <- quote({
    mu ~ dnorm(0, 1)
    for (i in 1:5) {
      for (j in 1:5) {
        z[i, j] ~ dnorm(mu, 1)
      }
    }
  })
  inits <- list(mu = 0.1, z = matrix(rnorm(25), nrow = 5))
  mclass <- nimbleModel::nimbleModel(code, inits = inits, returnClass = TRUE)
  m <- mclass$new()

  foo0 <- nimbleFunction(
    setup = function(m_, node) {},
    run = function() {
      ans <- m_[[node]]
      m_[[node]] <<- ans + 1
      return(ans)
      returnType(double())
    },
    check = FALSE
  )
  foo1 <- nimbleFunction(
    setup = function(m_, node) {},
    run = function() {
      ans <- m_[[node]]
      m_[[node]] <<- ans + 1
      return(ans)
      returnType(double(1))
    },
    check = FALSE
  )
  foo2 <- nimbleFunction(
    setup = function(m_, node) {},
    run = function() {
      ans <- m_[[node]]
      m_[[node]] <<- ans + 1
      return(ans)
      returnType(double(2))
    },
    check = FALSE
  )
  vr <- nimbleModel::varRangeClass
  obj0 <- foo0(m, vr$new("z[3, 2]")) # scalar: pointer case
  obj1 <- foo1(m, vr$new("z[2:4, 2]"))
  obj1b <- foo1(m, vr$new("z[3:3, 2]")) # a sequence keeps its dimension (option b)
  obj2 <- foo2(m, vr$new("z[2:3, 4:5]"))
  obj2b <- foo2(m, vr$new("z"))

  comp <- compileNimble(obj0, obj1, obj1b, obj2, obj2b, m)
  check_one <- function(cobj, expected, rows, cols) {
    z <- nCompiler::value(comp$m, "z")
    expect_equal(cobj$run(), expected(z))
    zAdd <- z
    zAdd[, ] <- 0
    zAdd[rows, cols] <- 1
    expect_equal(nCompiler::value(comp$m, "z"), z + zAdd)
  }
  check_one(comp$obj0, \(z) z[3, 2], 3, 2)
  check_one(comp$obj1, \(z) z[2:4, 2], 2:4, 2)
  check_one(comp$obj1b, \(z) z[3, 2], 3, 2)
  check_one(comp$obj2, \(z) z[2:3, 4:5], 2:3, 4:5)
  check_one(comp$obj2b, \(z) z, 1:5, 1:5)

  rm(comp)
  gc()
})

test_that("model[[node]] gives an error for a varRange that is not a block", {
  code <- quote({
    for (i in 1:5) y[i] ~ dnorm(0, 1)
  })
  m <- nimbleModel::nimbleModel(code, inits = list(y = 1:5), returnClass = TRUE)$new()
  foo <- nimbleFunction(
    setup = function(m_, node) {},
    run = function() {
      ans <- m_[[node]]
      return(ans)
      returnType(double(1))
    },
    check = FALSE
  )
  obj <- foo(m, nimbleModel::varRangeClass$new("y[c(1, 3)]"))
  expect_error(compileNimble(obj, m), "values\\(\\)")
})

test_that("model[[node, as = T]] works", {
  set.seed(1)
  code <- quote({
    mu ~ dnorm(0, 1)
    for (i in 1:5) {
      for (j in 1:5) {
        z[i, j] ~ dnorm(mu, 1)
      }
    }
  })
  inits <- list(mu = 0.1, z = matrix(rnorm(25), nrow = 5))
  mclass <- nimbleModel::nimbleModel(code, inits = inits, returnClass = TRUE)
  m <- mclass$new()

  runA0 <- function() {
    ans <- m_[[node, as = double()]]
    m_[[node, as = double()]] <<- ans + 1
    return(ans)
    returnType(double())
  }
  runA1 <- function() {
    ans <- m_[[node, as = double(1)]]
    m_[[node, as = double(1)]] <<- ans + 1
    return(ans)
    returnType(double(1))
  }
  fooA0 <- nimbleFunction(setup = function(m_, node) {}, run = runA0, check = FALSE)
  fooA1 <- nimbleFunction(setup = function(m_, node) {}, run = runA1, check = FALSE)
  fooA2 <- nimbleFunction(
    setup = function(m_, node) {},
    run = function() {
      ans <- m_[[node, as = double(2)]]
      m_[[node, as = double(2)]] <<- ans + 1
      return(ans)
      returnType(double(2))
    },
    check = FALSE
  )
  fooLit <- nimbleFunction(
    setup = function(m_) {},
    methods = list(
      get1 = function() {
        ans <- m_[["z[2:2, 1:3]", as = double(1)]]
        m_[["z[2:2, 1:3]", as = double(1)]] <<- ans + 1
        return(ans)
        returnType(double(1))
      },
      get0 = function() {
        ans <- m_[["z[4:4, 5]", as = double(), flex = TRUE]]
        return(ans)
        returnType(double())
      }
    ),
    check = FALSE
  )
  vr <- nimbleModel::varRangeClass
  # A setup variable must have the same type in all instances of a nimbleFunction,
  # so varRange nodes use separate nimbleFunctions.
  fooA1v <- nimbleFunction(setup = function(m_, node) {}, run = runA1, check = FALSE)
  fooA0v <- nimbleFunction(setup = function(m_, node) {}, run = runA0, check = FALSE)
  # Instances of one nimbleFunction may have different block shapes, since the type comes from T.
  objA1a <- fooA1(m, "z[2:4, 2]") # same nDim
  objA1b <- fooA1(m, "z[3:3, 1:4]") # a 1 x 4 block viewed as 1D
  objA1c <- fooA1v(m, vr$new("z[5, 2:3]"))
  objA2 <- fooA2(m, "z[1, 2:5]") # a 1D block viewed as 2D (4 x 1)
  objA0a <- fooA0(m, "z[3:3, 2]") # one element, kept dimension, viewed as a scalar
  objA0b <- fooA0v(m, vr$new("z[1, 1]"))
  objLit <- fooLit(m)

  comp <- compileNimble(objA1a, objA1b, objA1c, objA2, objA0a, objA0b, objLit, m)
  check_one <- function(cobj, expected, rows, cols, method = "run") {
    z <- nCompiler::value(comp$m, "z")
    expect_equal(cobj[[method]](), expected(z))
    zAdd <- z
    zAdd[, ] <- 0
    zAdd[rows, cols] <- 1
    expect_equal(nCompiler::value(comp$m, "z"), z + zAdd)
  }
  check_one(comp$objA1a, \(z) z[2:4, 2], 2:4, 2)
  check_one(comp$objA1b, \(z) z[3, 1:4], 3, 1:4)
  check_one(comp$objA1c, \(z) z[5, 2:3], 5, 2:3)
  check_one(comp$objA2, \(z) matrix(z[1, 2:5], ncol = 1), 1, 2:5)
  check_one(comp$objA0a, \(z) z[3, 2], 3, 2)
  check_one(comp$objA0b, \(z) z[1, 1], 1, 1)
  check_one(comp$objLit, \(z) z[2, 1:3], 2, 1:3, method = "get1")
  expect_equal(comp$objLit$get0(), nCompiler::value(comp$m, "z")[4, 5])

  rm(comp)
  gc()
})

test_that("model[[node, as = T]] gives errors for invalid uses", {
  code <- quote({
    for (i in 1:3) for (j in 1:3) z[i, j] ~ dnorm(0, 1)
  })
  m <- nimbleModel::nimbleModel(code, inits = list(z = matrix(1:9, 3)), returnClass = TRUE)$new()
  make_nf <- function(body, rt = quote(double(1))) {
    run <- substitute(function() {
      ans <- BODY
      return(ans)
      returnType(RT)
    }, list(BODY = body, RT = rt)) |> eval()
    nimbleFunction(setup = function(m_, node) {}, run = run, check = FALSE)
  }
  # Make the instance first: compileNimble names its arguments by deparsing them, and a
  # long argument expression that deparses to several lines gives a warning there.
  try_compile <- function(body, node, rt = quote(double(1))) {
    obj <- make_nf(body, rt)(m, node)
    compileNimble(obj, m)
  }
  expect_error(
    try_compile(quote(m_[[node, as = integer(1)]]), "z[1, ]"),
    "double type"
  )
  expect_error(
    try_compile(quote(m_[[node, as = double(1), flex = FALSE]]), "z[1, ]"),
    "flex = FALSE"
  )
  expect_error(
    try_compile(quote(m_[[node, double(1)]]), "z[1, ]"),
    "must be named"
  )
  # flex = TRUE without `as` needs a name with no indexing
  expect_error(
    try_compile(quote(nAs(m_[[node, flex = TRUE]], double(1))), "z[1, ]"),
    "as = T"
  )
  expect_error(
    try_compile(quote(nAs(m_[["z[1, ]", flex = TRUE]], double(1))), "z"),
    "as = T"
  )
  expect_error(
    try_compile(quote(nAs(m_[[node, flex = TRUE]], double(1))), nimbleModel::varRangeClass$new("z")),
    "as = T"
  )
  # a scalar T needs a block with one element
  expect_error(
    try_compile(quote(m_[[node, as = double()]]), "z[1:2, 1]", quote(double())),
    "one element"
  )
  # a 2 x 2 block cannot be viewed as 1D (flex rule, checked in cpp_init_)
  expect_error(
    try_compile(quote(m_[[node, as = double(1)]]), "z[1:2, 1:2]"),
    "Cannot create requested variable block"
  )
})

test_that("model[[v, flex = TRUE]] passes through to run-time lookup by name", {
  set.seed(1)
  code <- quote({
    mu ~ dnorm(0, 1)
    for (i in 1:3) {
      y[i] ~ dnorm(mu, 1)
      for (j in 1:4) {
        z[i, j] ~ dnorm(mu, 1)
      }
    }
  })
  inits <- list(mu = 0.1, y = rnorm(3), z = matrix(rnorm(12), nrow = 3))
  m <- nimbleModel::nimbleModel(code, inits = inits, returnClass = TRUE)$new()

  foo <- nimbleFunction(
    setup = function(m_, node) {},
    methods = list(
      # v from setup
      getSetup = function() {
        return(nAs(m_[[node, flex = TRUE]], double(1)))
        returnType(double(1))
      },
      # v as a run-time argument
      getArg = function(vn = character()) {
        return(nAs(m_[[vn, flex = TRUE]], double(1)))
        returnType(double(1))
      },
      # v as a literal; flex rule view of the 3 x 4 matrix as 2D
      getLit = function() {
        return(nAs(m_[["z", flex = TRUE]], double(2)))
        returnType(double(2))
      },
      setArg = function(vn = character(), x = double(1)) {
        nAs(m_[[vn, flex = TRUE]], double(1)) <<- x
      }
    ),
    check = FALSE
  )
  obj <- foo(m, "y")
  comp <- compileNimble(obj, m)
  expect_equal(comp$obj$getSetup(), inits$y)
  expect_equal(comp$obj$getArg("y"), inits$y)
  expect_equal(comp$obj$getArg("mu"), inits$mu)
  expect_equal(comp$obj$getLit(), inits$z)
  comp$obj$setArg("y", c(10, 20, 30))
  expect_equal(nCompiler::value(comp$m, "y"), c(10, 20, 30))

  rm(comp)
  gc()
})

# KNOWN ISSUE (run with RUN_FAILING_TESTS=1; see test_utils.R).
#
# model[[node]] in run code is compiled to a pointer (scalar node, from
# singleModelIndexAccess_SetupTemplate via make_scalarPtr_from_var_inds) or a StridedTensorMap
# (non-scalar node, from map_SetupTemplate via rebind_STM_from_var_inds) into the model variable's
# data, set up once in cpp_init_. If the variable's memory is later replaced, those point
# at freed memory. This happens e.g. when a whole variable of a compiled model is assigned
# from R: nCompiler::value(cm, "y") <- ... moves a new Eigen::Tensor into the model's member
# (the ETaccessor setter does obj = as<ET>(Sinput)). Scalar model variables (plain double
# members, e.g. mu) are not affected. Found 2026-10-06.
#
# Design direction discussed (not yet decided):
#  - Keep the precomputed strides and offsets, which stay valid since a model variable's size
#    and shape don't change, and refresh only the data pointer on each use. In a
#    StridedTensorMap, m_data is the base of the whole source tensor (offsets are in
#    m_startIndices), so a cheap set_data(Scalar*) returning *this would suffice.
#  - In cpp_init_, keep a pointer to the model's member Eigen::Tensor object (whose address is
#    stable even when its buffer moves), e.g. from access(var)->ref<K, double>(), or keep the
#    ETaccessor as multiCopier_model_nC_base does (it refreshes data pointers in setActiveRow).
#  - Refresh on each use, not once at method entry: a method may call code (including R) that
#    replaces a model variable's memory before returning. In run code the replacement must
#    remain a typed expression (not plain nCpp), so it needs the field types from makeFields.
#  - multiCopier_model_nC_base::setActiveRow calls acc->S<double>() per variable per call,
#    which now goes through typed_cast (a string comparison); caching typed pointers in init()
#    would make that cheaper.
RUN_FAILING_TESTS <- FALSE
if (RUN_FAILING_TESTS) {
  test_that("model[[node]] still reaches the model variable after its memory is replaced (known failure)", {
    code <- quote({
      mu ~ dnorm(0, 1)
      for (i in 1:3) y[i] ~ dnorm(mu, 1)
    })
    m <- nimbleModel::nimbleModel(code, inits = list(mu = 0.5), data = list(y = 1:3), returnClass = TRUE)$new()
    fooS <- nimbleFunction(
      setup = function(m_, node) {},
      run = function() {
        ans <- m_[[node]]
        return(ans)
        returnType(double())
      },
      check = FALSE
    )
    fooV <- nimbleFunction(
      setup = function(m_, node) {},
      run = function() {
        ans <- m_[[node]]
        return(ans)
        returnType(double(1))
      },
      check = FALSE
    )
    objS <- fooS(m, "y[2]") # scalar node: pointer case
    objV <- fooV(m, "y[2:3]") # non-scalar node: StridedTensorMap case
    comp <- compileNimble(objS, objV, m)
    expect_equal(comp$objS$run(), 2)
    expect_equal(comp$objV$run(), c(2, 3))
    nCompiler::value(comp$m, "y") <- c(1, 5, 7) # replaces y's memory
    expect_equal(comp$objS$run(), 5)
    expect_equal(comp$objV$run(), c(5, 7))
    rm(comp)
    gc()
  })
}
