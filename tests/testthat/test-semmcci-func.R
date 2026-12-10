## ---- test-semmcci-func
lapply(
  X = 1,
  FUN = function(i, text) {
    testthat::skip_on_cran()
    testthat::test_that(
      desc = paste(text, "parallel draws and unnamed output"),
      code = {
        testthat::skip_on_os(os = "windows")
        coef <- as.list(x = c(-1, -0.5, 0, 0.5, 1))
        serial <- semmcci::Func(
          coef = coef,
          func = exp,
          est = 0,
          alpha = 0.05
        )
        parallel <- semmcci::Func(
          coef = coef,
          func = exp,
          est = 0,
          alpha = 0.05,
          ncores = 2
        )
        testthat::expect_equal(
          object = parallel$thetahatstar,
          expected = serial$thetahatstar
        )
        # exp() returns an unnamed value: the interval has no row names
        ci <- stats::confint(object = serial)
        testthat::expect_equal(
          object = dim(x = ci),
          expected = c(1L, 2L)
        )
      }
    )
  },
  text = "test-semmcci-func"
)
