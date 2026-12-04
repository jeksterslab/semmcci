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
#> cp                 0.0665 0.0943 5 -0.0202 0.2080
#> b                  0.4601 0.0692 5  0.3810 0.5416
#> a                  0.2043 0.1047 5  0.0676 0.3104
#> cond~~cond         1.0000 0.0000 5  1.0000 1.0000
#> reaction~~reaction 0.7714 0.0496 5  0.7032 0.8217
#> pmi~~pmi           0.9583 0.0408 5  0.9036 0.9948
#> indirect           0.2904 0.0365 5  0.0352 0.1182
#> direct             3.9854 0.0943 5 -0.0202 0.2080
#> total              0.9733 0.1187 5  0.0441 0.3244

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
#> cp                 0.0591 0.0980 5 -0.0595 0.1697
#> b                  0.4749 0.0793 5  0.3574 0.5540
#> a                  0.2252 0.0962 5  0.1075 0.3511
#> cond~~cond         1.0000 0.0000 5  1.0000 1.0000
#> reaction~~reaction 0.7583 0.0686 5  0.6825 0.8296
#> pmi~~pmi           0.9493 0.0437 5  0.8760 0.9870
#> indirect           0.1069 0.0381 5  0.0568 0.1507
#> direct             0.0591 0.0980 5 -0.0595 0.1697
#> total              0.1660 0.1067 5  0.0456 0.2955
```
