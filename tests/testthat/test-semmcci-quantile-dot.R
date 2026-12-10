## ---- test-semmcci-quantile-dot
lapply(
  X = 1,
  FUN = function(i, text) {
    testthat::skip_on_cran()
    testthat::test_that(
      desc = paste(text, "matches stats::quantile() type 7"),
      code = {
        x <- c(3, 1, 2, 5, 4)
        probs <- c(0, 0.1, 0.5, 0.975, 1)
        testthat::expect_equal(
          object = semmcci:::.Quantile(
            x = x,
            probs = probs
          ),
          expected = unname(
            obj = stats::quantile(
              x = x,
              probs = probs
            )
          )
        )
        testthat::expect_equal(
          object = semmcci:::.Quantile(
            x = rep(
              x = 2,
              times = 4
            ),
            probs = 0.3
          ),
          expected = 2
        )
        testthat::expect_true(
          object = all(
            x = is.na(
              x = semmcci:::.Quantile(
                x = numeric(length = 0),
                probs = c(0.025, 0.975)
              )
            )
          )
        )
        testthat::expect_error(
          object = semmcci:::.Quantile(
            x = x,
            probs = 2
          ),
          regexp = "probabilities"
        )
      }
    )
  },
  text = "test-semmcci-quantile-dot"
)
