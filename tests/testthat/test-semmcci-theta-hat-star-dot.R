## ---- test-semmcci-theta-hat-star-dot
lapply(
  X = 1,
  FUN = function(i,
                 text) {
    message(text)
    testthat::skip_on_cran()
    location <- c(
      a = 0.5,
      b = 1,
      c = -1
    )
    scale <- stats::toeplitz(x = (3:1) / 3)
    testthat::test_that(
      desc = paste(text, "eigen and svd give the same draws"),
      code = {
        draws <- lapply(
          X = c("eigen", "svd"),
          FUN = function(decomposition) {
            set.seed(seed = 42)
            semmcci:::.ThetaHatStar(
              R = 100L,
              scale = scale,
              location = location,
              decomposition = decomposition
            )$thetahatstar
          }
        )
        testthat::expect_equal(
          object = draws[[1]],
          expected = draws[[2]]
        )
      }
    )
  },
  text = "test-semmcci-theta-hat-star-dot"
)
