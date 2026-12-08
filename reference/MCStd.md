# Standardized Monte Carlo Confidence Intervals

Calculates standardized Monte Carlo confidence intervals for free and
defined parameters.

## Usage

``` r
MCStd(mc, alpha = c(0.001, 0.01, 0.05))
```

## Arguments

- mc:

  Output of the
  [`MC()`](https://jeksterslab.github.io/semmcci/reference/MC.md) or
  [`MCMI()`](https://jeksterslab.github.io/semmcci/reference/MCMI.md)
  function.

- alpha:

  Numeric vector. Significance level \\(\alpha\\).

## Value

Returns an object of class `semmcci` which is a list with the following
elements:

- call:

  Function call.

- args:

  List of function arguments.

- thetahat:

  Parameter estimates \\(\hat{\theta}\\).

- thetahatstar:

  Sampling distribution of parameter estimates
  \\(\hat{\theta}^{\ast}\\).

- fun:

  Function used ("MCStd").

## Details

The empirical sampling distribution of parameter estimates from the
argument `mc` is standardized, that is, each randomly generated vector
of parameters is standardized. Defined parameters are computed from the
standardized component parameters. Confidence intervals are generated
using the standardized empirical sampling distribution.

Let \\(s \left( \boldsymbol{\theta} \right)\\) map the unstandardized
parameters to the completely standardized solution
(`lavaan::standardizedSolution(type = "std.all")`): a regression
coefficient of \\(y\\) on \\(x\\) becomes \\(\beta \\, \sigma\_{x} /
\sigma\_{y}\\) with model-implied standard deviations, a covariance
becomes a correlation, and a variance becomes a proportion of the
model-implied variance. The standardized draws are \\(s \left(
\hat{\boldsymbol{\theta}}^{\ast}\_{r} \right)\\), with the draws
\\(\hat{\boldsymbol{\theta}}^{\ast}\_{r}\\) from `mc` (see
[`MC()`](https://jeksterslab.github.io/semmcci/reference/MC.md) and
[`MCMI()`](https://jeksterslab.github.io/semmcci/reference/MCMI.md)),
and a defined parameter \\(\phi = h \left( \boldsymbol{\theta}
\right)\\) is computed from the standardized component parameters,
\\(\hat{\phi}^{\ast}\_{r} = h \left( s \left(
\hat{\boldsymbol{\theta}}^{\ast}\_{r} \right) \right)\\). The confidence
intervals are the percentile intervals \\(\left\[ \hat{G}^{-1} \left(
\alpha / 2 \right), \hat{G}^{-1} \left( 1 - \alpha / 2 \right)
\right\]\\), where \\(\hat{G}\\) is the empirical distribution function
of the draws (Preacher & Selig, 2012).

## References

Pesigan, I. J. A., & Cheung, S. F. (2024). Monte Carlo confidence
intervals for the indirect effect with missing data. *Behavior Research
Methods*.
[doi:10.3758/s13428-023-02114-4](https://doi.org/10.3758/s13428-023-02114-4)

Preacher, K. J., & Selig, J. P. (2012). Advantages of Monte Carlo
confidence intervals for indirect effects. *Communication Methods and
Measures*, *6*(2), 77–98.
[doi:10.1080/19312458.2012.679848](https://doi.org/10.1080/19312458.2012.679848)

## See also

Other Monte Carlo in Structural Equation Modeling Functions:
[`Func()`](https://jeksterslab.github.io/semmcci/reference/Func.md),
[`MC()`](https://jeksterslab.github.io/semmcci/reference/MC.md),
[`MCFunc()`](https://jeksterslab.github.io/semmcci/reference/MCFunc.md),
[`MCGeneric()`](https://jeksterslab.github.io/semmcci/reference/MCGeneric.md),
[`MCMI()`](https://jeksterslab.github.io/semmcci/reference/MCMI.md)

## Author

Ivan Jacob Agaloos Pesigan

## Examples

``` r
library(semmcci)
library(lavaan)

# Data ---------------------------------------------------------------------
data("Tal.Or", package = "psych")
df <- mice::ampute(Tal.Or)$amp

# Monte Carlo --------------------------------------------------------------
## Fit Model in lavaan -----------------------------------------------------
model <- "
  reaction ~ cp * cond + b * pmi
  pmi ~ a * cond
  cond ~~ cond
  indirect := a * b
  direct := cp
  total := cp + (a * b)
"
fit <- sem(data = df, model = model, missing = "fiml")

## MC() --------------------------------------------------------------------
unstd <- MC(
  fit,
  R = 5L, # use a large value e.g., 20000L for actual research
  alpha = 0.05
)

## Standardized Monte Carlo ------------------------------------------------
MCStd(unstd, alpha = 0.05)
#> Standardized Monte Carlo Confidence Intervals
#>                       est     se R    2.5%  97.5%
#> cp                 0.0665 0.0827 5 -0.0742 0.1284
#> b                  0.4601 0.0821 5  0.3023 0.4922
#> a                  0.2043 0.1026 5  0.0535 0.3045
#> cond~~cond         1.0000 0.0000 5  1.0000 1.0000
#> reaction~~reaction 0.7714 0.0667 5  0.7185 0.8869
#> pmi~~pmi           0.9583 0.0374 5  0.9067 0.9966
#> indirect           0.2904 0.0440 5  0.0251 0.1333
#> direct             3.9854 0.0827 5 -0.0742 0.1284
#> total              0.9733 0.1139 5 -0.0491 0.2242

# Monte Carlo (Multiple Imputation) ----------------------------------------
## Multiple Imputation -----------------------------------------------------
mi <- mice::mice(
  data = df,
  print = FALSE,
  m = 5L, # use a large value e.g., 100L for actual research,
  seed = 42
)

## Fit Model in lavaan -----------------------------------------------------
fit <- sem(data = df, model = model) # use default listwise deletion

## MCMI() ------------------------------------------------------------------
unstd <- MCMI(
  fit,
  mi = mi,
  R = 5L, # use a large value e.g., 20000L for actual research
  alpha = 0.05
)

## Standardized Monte Carlo ------------------------------------------------
MCStd(unstd, alpha = 0.05)
#> Standardized Monte Carlo Confidence Intervals
#>                       est     se R    2.5%  97.5%
#> cp                 0.0591 0.0767 5 -0.0309 0.1492
#> b                  0.4749 0.0851 5  0.3862 0.6000
#> a                  0.2252 0.0549 5  0.1599 0.2841
#> cond~~cond         1.0000 0.0000 5  1.0000 1.0000
#> reaction~~reaction 0.7583 0.0917 5  0.6319 0.8471
#> pmi~~pmi           0.9493 0.0245 5  0.9193 0.9744
#> indirect           0.1069 0.0367 5  0.0619 0.1383
#> direct             0.0591 0.0767 5 -0.0309 0.1492
#> total              0.1660 0.1048 5  0.0488 0.2875
```
