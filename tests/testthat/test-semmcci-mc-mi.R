## ---- test-semmcci-mc-mi
lapply(
  X = 1,
  FUN = function(i, text) {
    testthat::skip_on_cran()
    testthat::test_that(
      desc = paste(text, "chol draws and an invalid mi argument"),
      code = {
        set.seed(seed = 42)
        n <- 100
        x <- stats::rnorm(n = n)
        m <- 0.3 * x + stats::rnorm(n = n)
        y <- 0.3 * m + stats::rnorm(n = n)
        data <- data.frame(x, m, y)
        model <- "
          y ~ cp * x + b * m
          m ~ a * x
          ab := a * b
        "
        fit <- lavaan::sem(
          data = data,
          model = model,
          fixed.x = FALSE
        )
        # three complete copies: the pooled estimates equal the single fit
        mi <- list(
          data,
          data,
          data
        )
        out <- semmcci::MCMI(
          lav = fit,
          mi = mi,
          R = 100L,
          decomposition = "chol",
          seed = 42
        )
        testthat::expect_identical(
          object = out$args$decomposition,
          expected = "chol"
        )
        testthat::expect_equal(
          object = unname(obj = out$thetahat$est[["ab"]]),
          expected = unname(
            obj = lavaan::coef(
              object = fit,
              type = "user"
            )[["ab"]]
          )
        )
        testthat::expect_error(
          object = semmcci::MCMI(
            lav = fit,
            mi = 1
          ),
          regexp = "Invalid"
        )
      }
    )
  },
  text = "test-semmcci-mc-mi"
)
