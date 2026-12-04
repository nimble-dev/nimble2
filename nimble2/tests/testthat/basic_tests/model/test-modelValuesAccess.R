# library(nimble2)

# devtools::load_all()
nimbleOptions(enableDerivs = FALSE)

nCompiler::nOptions(pause_after_writing_files = FALSE)
BROWSE_COMPILE_NIMBLE <- FALSE

test_that("basic modelValues access works", {
  varInfo <- list(
    vars = list(
      mu = list(name = "mu", nDim = 1),
      cov = list(name = "cov", nDim = 2)
    ),
    sizes = list(
      mu = 3,
      cov = c(2, 3)
    )
  )
  mvClass <- nimbleModel:::make_modelValues_nClass(varInfo)
  # CmvClass <- nCompiler::nCompile(mvClass)
  # CmvClass$new()$defaultSizes

  foo <- nimbleFunction(
    setup = function(mvClass) {
      mv <- mvClass$new()
    },
    run = function(i = integer(0)) {
      ans <- mv["mu", i]
      return(ans)
      returnType(double(1))
    },
    methods = list(
      set_mv_mu = function(x = double(1), i = integer(0)) {
        mv["mu", i] <<- x
      }
    ),
    check = FALSE
  )
  foo1 <- foo(mvClass)
  #  devtools::load_all()
  # undebug(nCompiler:::new.loadedObjectEnv_full)
  cfoo1 <- compileNimble(foo1)

  derived_class_ID <- nimbleModel:::modelValues(varInfo, .ID = TRUE)
  expect_true(inherits(foo1$mv, "modelValues"))
  expect_true(inherits(foo1$mv, derived_class_ID))

  expect_true(inherits(cfoo1$mv, "modelValues")) # makeTypeObj makes it a base ptr only
  expect_false(inherits(cfoo1$mv, derived_class_ID))

  expect_true(cfoo1$mv$isCompiled())
  expect_equal(cfoo1$mv$getLength(), 0)
  cfoo1$mv$resize(2)
  expect_equal(cfoo1$mv$getLength(), 2)
  expect_equal(nCompiler::value(cfoo1$mv, "mu") |> as.list(), rep(c(0, 0, 0) |> list(), 2))
  expect_equal(cfoo1$mv["mu", 1], c(0, 0, 0))
  expect_true(all(c("mu", "cov") %in% nCompiler::interface_names(cfoo1$mv)))

  cfoo1$mv["mu", 1] <- 1:3
  cfoo1$mv["mu", 2] <- 4:6
  expect_equal(cfoo1$mv["mu", 1], 1:3)
  expect_equal(cfoo1$mv["mu", 2], 4:6)
  expect_equal(cfoo1$run(1), 1:3)
  expect_equal(cfoo1$run(2), 4:6)
  cfoo1$set_mv_mu(7:9, 1)
  expect_equal(cfoo1$mv["mu", 1], 7:9)
  cfoo1$set_mv_mu(10:12, 2)
  expect_equal(cfoo1$mv["mu", 2], 10:12)
  rm(cfoo1)
  gc()
})

test_that("resize and getsize of a modelValues work in compiled run code", {
  code <- nimbleModel::nimbleCode({
    mu ~ dnorm(0, 1)
    for (i in 1:3) y[i] ~ dnorm(mu, 1)
  })
  m <- nimbleModel::nimbleModel(code, inits = list(mu = 0, y = 1:3))
  nf <- nimbleFunction(
    setup = function(model) {
      mv <- nimbleModel:::modelValues(model)$new()
    },
    run = function(n = integer()) {
      resize(mv, n)
      return(getsize(mv))
      returnType(integer())
    },
    methods = list(
      fill = function() {
        for (i in 1:getsize(mv)) mv["mu", i] <- i
      },
      getMu = function(i = integer()) {
        return(mv["mu", i])
        returnType(double())
      }
    )
  )
  obj <- nf(m)
  expect_equal(obj$run(4), 4)
  comp <- compileNimble(obj, m)
  Cobj <- comp$obj
  expect_equal(Cobj$run(5), 5)
  Cobj$fill()
  expect_equal(Cobj$getMu(5), 5)
  expect_equal(Cobj$run(2), 2)
  expect_equal(Cobj$getMu(2), 2)
  rm(obj, Cobj, comp)
  gc()
})
