#' Generate Random Variates from the Gaussian Distribution
#' (Eigen Decomposition)
#'
#' The draws are \eqn{\boldsymbol{Z} \boldsymbol{V}
#' \boldsymbol{D}^{1 / 2} \boldsymbol{V}^{\prime}},
#' with the eigenvectors \eqn{\boldsymbol{V}}
#' and the eigenvalues \eqn{\boldsymbol{D}}
#' (negative eigenvalues are set to zero).
#' They do not depend on the signs of the eigenvectors.
#'
#' @author Ivan Jacob Agaloos Pesigan
#'
#' @param Z Numeric matrix.
#'   `n` by `k` matrix of independent random variates
#'   from the standard univariate normal distribution
#'   \eqn{\boldsymbol{Z}}.
#' @param eigen Object.
#'   Result of [eigen()].
#'
#' @return Numeric matrix.
#'
#' @family Random Gaussian Functions
#' @keywords randomGaussian random eigen internal
#' @noRd
.RandomGaussianEigen <- function(Z,
                                 eigen) {
  # symmetric square root: the signs of the eigenvectors are arbitrary
  # (they can change with the number of BLAS threads) and cancel here
  Z %*% (
    eigen$vectors %*% (
      t(x = eigen$vectors) * sqrt(
        x = pmax(
          eigen$values,
          0
        )
      )
    )
  )
}
