## ---- test-semmcci-get-user-dot
lapply(
  X = 1,
  FUN = function(i, text) {
    testthat::skip_on_cran()
    fit <- .TestFitMean()
    testthat::test_that(
      desc = paste(
        text,
        "equals lavaan::lav_model_get_parameters"
      ),
      code = {
        testthat::expect_equal(
          object = .GetUser(
            lavmodel = fit@Model
          ),
          expected = lavaan::lav_model_get_parameters(
            lavmodel = fit@Model,
            type = "user",
            extra = TRUE
          ),
          tolerance = 1e-12
        )
      }
    )
    testthat::test_that(
      desc = paste(text, "equality, inequality, and bound constraints"),
      code = {
        for (case in list(
          list(
            model = "
              y ~ b1 * x1 + b2 * x2 + b3 * x3
              b1 == b2
            ",
            bounds = "none"
          ),
          list(
            model = "
              y ~ b1 * x1 + b2 * x2 + b3 * x3
              b1 + b3 > 0
              b2 > 0
            ",
            bounds = "standard"
          )
        )) {
          fit <- suppressWarnings(
            expr = lavaan::sem(
              model = case$model,
              data = .TestData(),
              bounds = case$bounds
            )
          )
          testthat::expect_equal(
            object = .GetUser(lavmodel = fit@Model),
            expected = lavaan::lav_model_get_parameters(
              lavmodel = fit@Model,
              type = "user",
              extra = TRUE
            )
          )
        }
      }
    )
  },
  text = "test-semmcci-get-user-dot"
)
