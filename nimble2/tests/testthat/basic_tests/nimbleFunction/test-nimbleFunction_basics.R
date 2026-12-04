library(testthat)
library(nimble2)
nimbleOptions(enableDerivs = FALSE)

BROWSE_COMPILE_NIMBLE <- FALSE

test_that("nimbleFunction with setup code compiles and works", {
  nf <- nimbleFunction(
    setup = function() {
      x <- 1:3
    },
    run = function(y = double(1)) {
      ans <- x + y
      return(ans)
      returnType(double(1))
    },
    check = FALSE
  )
  expect_false(is.nf(nf))
  expect_true(nimble2:::is.nfGenerator(nf))
  nf1 <- nf()
  expect_true(is.nf(nf1))
  expect_equal(nf1$run(1:3), 2 * (1:3))

  cnf <- compileNimble(nf1)
  expect_equal(cnf$run(2:4), 1:3 + 2:4)
  expect_equal(cnf$x, 1:3)
  cnf$x <- 11:13
  expect_equal(cnf$run(2:4), 11:13 + 2:4)
})


# devtools::load_all()
nimbleOptions(enableDerivs = FALSE)
BROWSE_COMPILE_NIMBLE <- FALSE

test_that("nimbleFunction containing another nimbleFunction compiles and works", {
  nf_inner <- nimbleFunction(
    setup = TRUE,
    run = function(y = double(1)) {
      return(2 * y)
      returnType(double(1))
    },
    check = FALSE
  )

  nf <- nimbleFunction(
    setup = function() {
      x <- 1:3
      my_inner <- nf_inner()
    },
    run = function(y = double(1)) {
      ans <- my_inner$run(x + y)
      return(ans)
      returnType(double(1))
    },
    check = FALSE
  )
  nf1 <- nf()
  expect_true(is.nf(nf1))
  expect_true(is.nf(nf1$my_inner))
  expect_equal(nf1$run(4:6), 2 * (1:3 + 4:6))

  cnf <- compileNimble(nf1)

  expect_equal(cnf$run(2:4), 2 * (1:3 + 2:4))
  expect_equal(cnf$x, 1:3)
  cnf$x <- 11:13
  expect_equal(cnf$run(2:4), 2 * (11:13 + 2:4))

  rm(cnf)
  gc()
})

test_that("integer and logical return types compile and work", {
  # No "possible use of R functions" note for integer() or logical() in returnType().
  expect_no_message(nf <- nimbleFunction(
    setup = TRUE,
    run = function(n = integer()) {
      x <- integer(n)
      x[1] <- 7L
      return(x)
      returnType(integer(1))
    },
    methods = list(
      getInt = function() {
        returnType(integer())
        return(3L)
      },
      isBig = function(v = double()) {
        return(v > 2)
        returnType(logical())
      }
    )
  ))
  expect_no_message(obj <- nf())
  expect_equal(obj$run(3), c(7L, 0L, 0L))
  expect_equal(obj$getInt(), 3L)
  expect_identical(obj$isBig(5), TRUE)
  Cobj <- compileNimble(obj)
  expect_equal(Cobj$run(3), c(7L, 0L, 0L))
  expect_equal(Cobj$getInt(), 3L)
  expect_identical(Cobj$isBig(5), TRUE)
  expect_identical(Cobj$isBig(1), FALSE)
  rm(obj, Cobj)
  gc()
})
