## ---- test-semmcci-std-lav-dot
lapply(
  X = 1,
  FUN = function(i, text) {
    testthat::skip_on_cran()
    fit <- .TestFitMean()
    testthat::test_that(
      desc = paste(
        text,
        "standardized solution of the regression coefficients"
      ),
      code = {
        std <- .StdLav(
          est = lavaan::coef(object = fit),
          object = fit
        )
        std_lav <- lavaan::standardizedSolution(object = fit)
        reg <- std_lav$op == "~" & std_lav$rhs != "1"
        testthat::expect_equal(
          object = unname(obj = std[1:3]),
          expected = std_lav[reg, "est.std"],
          tolerance = 1e-6
        )
      }
    )
    testthat::test_that(
      desc = paste(text, "standardized solution in two groups"),
      code = {
        data <- .TestData()
        data$g <- rep(
          x = c("a", "b"),
          times = 50
        )
        fit_mg <- lavaan::sem(
          model = "y ~ x1 + x2",
          data = data,
          group = "g"
        )
        std <- .StdLav(
          est = lavaan::coef(object = fit_mg),
          object = fit_mg
        )
        std_lav <- lavaan::standardizedSolution(object = fit_mg)
        reg <- which(x = lavaan::parTable(object = fit_mg)$op == "~")
        testthat::expect_equal(
          object = unname(obj = std[reg]),
          expected = std_lav[std_lav$op == "~", "est.std"],
          tolerance = 1e-6
        )
      }
    )
  },
  text = "test-semmcci-std-lav-dot"
)
