## ---- test-semmcci-mc-apply-dot
lapply(
  X = 1,
  FUN = function(i, text) {
    testthat::skip_on_cran()
    testthat::test_that(
      desc = paste(text, "gives NA rows for draws that fail"),
      code = {
        func <- function(x) {
          if (x[1] < 0) {
            stop("negative")
          }
          c(a = x[1], b = x[2])
        }
        out <- semmcci:::.MCApply(
          X = rbind(
            c(1, 2),
            c(-1, 3)
          ),
          FUN = func,
          p = 2
        )
        testthat::expect_equal(
          object = unname(obj = out[1L, ]),
          expected = c(1, 2)
        )
        testthat::expect_true(
          object = all(x = is.na(x = out[2L, ]))
        )
      }
    )
  },
  text = "test-semmcci-mc-apply-dot"
)
