# Shared test helpers (testthat sources helper-*.R before the tests).
# rProject writes this file once; it is yours after that.

# Slow tests: run on CI and on request, skipped in local builds and on CRAN.
.SkipSlow <- function() {
  testthat::skip_on_cran()
  testthat::skip_if_not(
    condition = Sys.getenv(x = "CI") == "true" ||
      Sys.getenv(x = "RPROJECT_SLOW_TESTS") == "true",
    message = "set RPROJECT_SLOW_TESTS=true to run slow tests"
  )
}

# Proprietary software: never on CI or CRAN, and only where it is found.
.SkipIfMissing <- function(program) {
  testthat::skip_on_cran()
  testthat::skip_on_ci()
  testthat::skip_if(
    condition = Sys.which(names = program) == "",
    message = paste0(program, " is not installed")
  )
}

# From the lavHelper test helper, for the tests of its copied functions.
.TestData <- function() {
  set.seed(seed = 1234)
  data.frame(
    y = stats::rnorm(n = 100),
    x1 = stats::rnorm(n = 100),
    x2 = stats::rnorm(n = 100),
    x3 = stats::rnorm(n = 100)
  )
}

# From the lavHelper test helper, for the tests of its copied functions.
.TestFitReg <- function(model = "y ~ b1 * x1 + b2 * x2 + b3 * x3") {
  suppressWarnings(
    expr = lavaan::sem(
      model = model,
      data = .TestData()
    )
  )
}

# From the lavHelper test helper, for the tests of its copied functions.
.TestFitMean <- function() {
  .TestFitReg(
    model = "
      y ~ b1 * x1 + b2 * x2 + b3 * x3
      y ~ b0 * 1
      x1 ~ mux1 * 1
      x2 ~ mux2 * 1
      x3 ~ mux3 * 1
      y ~~ s * y
      x1 ~~ s11 * x1
      x1 ~~ s12 * x2
      x1 ~~ s13 * x3
      x2 ~~ s22 * x2
      x2 ~~ s23 * x3
      x3 ~~ s33 * x3
    "
  )
}
