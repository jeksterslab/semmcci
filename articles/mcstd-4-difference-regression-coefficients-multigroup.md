# MCStd Function Use Case 4: Difference of Standardized Regression Coefficients in Multiple Groups

The
[`MCStd()`](https://jeksterslab.github.io/semmcci/reference/MCStd.md)
function is used to generate Monte Carlo confidence intervals for
differences between standardized regression coefficients in multiple
groups.

\
[`library`](https://rdrr.io/r/base/library.html)`(``package ``=`` ``semmcci``)`\
[`library`](https://rdrr.io/r/base/library.html)`(``package ``=`` ``lavaan``)`

## Data

In this example, we use data from Kwan & Chan (2014) with three groups
(Hong Kong, Japan, and Korea) where child’s reading ability ($`Y_{1}`$)
is regressed on parental occupational status ($`X_{1}`$), parental
educational level ($`X_{2}`$), and child’s home possession ($`X_{3}`$)

``` math
Y_{1}
    =
    \alpha_{1}
    +
    \gamma_{1}
    X_{1}
    +
    \gamma_{2}
    X_{2}
    +
    \gamma_{3}
    X_{3}
    +
    \zeta_{1} .
```

Note that $`\zeta_{1}`$ is the stochastic error term with expected value
of zero and finite variance $`\psi_{1}`$, $`\alpha_{1}`$ is the
intercept, and $`\gamma_{1}`$, $`\gamma_{2}`$, and $`\gamma_{3}`$ are
regression coefficients.

![A Three-Regressor Multiple Regression Model (Covariance
Structure)](https://raw.githubusercontent.com/jeksterslab/semmcci/main/.setup/latex/figures/png/kwan-2011-example-1.png)

A Three-Regressor Multiple Regression Model (Covariance Structure)

\
`knitr``::`[`kable`](https://rdrr.io/pkg/knitr/man/kable.html)`(`\
`  x ``=`` ``covs_hongkong``, digits ``=`` ``4``,`\
`  caption ``=`` ``"Covariance Matrix for Hong Kong"`\
`)`

|     |        Y1 |      X1 |      X2 |      X3 |
|:----|----------:|--------:|--------:|--------:|
| Y1  | 8176.0021 | 27.3990 | 28.2320 | 31.2722 |
| X1  |   27.3990 |  0.9451 |  0.6006 |  0.4326 |
| X2  |   28.2320 |  0.6006 |  0.7977 |  0.3779 |
| X3  |   31.2722 |  0.4326 |  0.3779 |  0.8956 |

Covariance Matrix for Hong Kong {.table}

\
`nobs_hongkong`\
`#> [1] 4625`

\
`knitr``::`[`kable`](https://rdrr.io/pkg/knitr/man/kable.html)`(`\
`  x ``=`` ``covs_japan``, digits ``=`` ``4``,`\
`  caption ``=`` ``"Covariance Matrix for Japan"`\
`)`

|     |        Y1 |      X1 |      X2 |      X3 |
|:----|----------:|--------:|--------:|--------:|
| Y1  | 9666.8658 | 34.2501 | 35.2189 | 30.6472 |
| X1  |   34.2501 |  1.0453 |  0.6926 |  0.5027 |
| X2  |   35.2189 |  0.6926 |  1.0777 |  0.4524 |
| X3  |   30.6472 |  0.5027 |  0.4524 |  0.9583 |

Covariance Matrix for Japan {.table}

\
`nobs_japan`\
`#> [1] 5943`

\
`knitr``::`[`kable`](https://rdrr.io/pkg/knitr/man/kable.html)`(`\
`  x ``=`` ``covs_korea``, digits ``=`` ``4``,`\
`  caption ``=`` ``"Covariance Matrix for Korea"`\
`)`

|     |        Y1 |      X1 |      X2 |      X3 |
|:----|----------:|--------:|--------:|--------:|
| Y1  | 8187.6921 | 31.6266 | 37.3062 | 30.9021 |
| X1  |   31.6266 |  0.9271 |  0.6338 |  0.4088 |
| X2  |   37.3062 |  0.6338 |  1.0007 |  0.3902 |
| X3  |   30.9021 |  0.4088 |  0.3902 |  0.8031 |

Covariance Matrix for Korea {.table}

\
`nobs_korea`\
`#> [1] 5151`

## Model Specification

We regress `Y1` on `X1`, `X2`, and `X3`. We label the regression
coefficient $`\gamma_{1}`$ for the three groups as `gamma1.g1`,
`gamma1.g2`, and `gamma1.g3`, $`\gamma_{2}`$ for the three groups as
`gamma2.g1`, `gamma2.g2`, and `gamma2.g3`, and $`\gamma_{3}`$ for the
three groups as `gamma3.g1`, `gamma3.g2`, and `gamma3.g3`.

\
`model`` ``<-`` ``"`\
`  Y1 ~ c(gamma1.g1, gamma1.g2, gamma1.g3) * X1`\
`  Y1 ~ c(gamma2.g1, gamma2.g2, gamma2.g3) * X2`\
`  Y1 ~ c(gamma3.g1, gamma3.g2, gamma3.g3) * X3`\
`  gamma1.g12 := gamma1.g1 - gamma1.g2`\
`  gamma1.g13 := gamma1.g1 - gamma1.g3`\
`  gamma1.g23 := gamma1.g2 - gamma1.g3`\
`  gamma2.g12 := gamma2.g1 - gamma2.g2`\
`  gamma2.g13 := gamma2.g1 - gamma2.g3`\
`  gamma2.g23 := gamma2.g2 - gamma2.g3`\
`  gamma3.g12 := gamma3.g1 - gamma3.g2`\
`  gamma3.g13 := gamma3.g1 - gamma3.g3`\
`  gamma3.g23 := gamma3.g2 - gamma3.g3`\
`"`

## Model Fitting

We can now fit the model using the
[`sem()`](https://rdrr.io/pkg/lavaan/man/sem.html) function from
`lavaan` with `mimic = "eqs"` to ensure compatibility with results from
Kwan & Chan (2011).

> **Note:** We recommend setting `fixed.x = FALSE` when generating
> standardized estimates and confidence intervals to model the variances
> and covariances of the exogenous observed variables if they are
> assumed to be random. If `fixed.x = TRUE`, which is the default
> setting in `lavaan`,
> [`MC()`](https://jeksterslab.github.io/semmcci/reference/MC.md) will
> fix the variances and the covariances of the exogenous observed
> variables to the sample values.

\
`fit`` ``<-`` ``lavaan``::`[`sem`](https://rdrr.io/pkg/lavaan/man/sem.html)`(`\
`  model ``=`` ``model``, mimic ``=`` ``"eqs"``, fixed.x ``=`` ``FALSE``,`\
`  sample.cov ``=`` `[`list`](https://rdrr.io/r/base/list.html)`(``covs_hongkong``, ``covs_japan``, ``covs_korea``)``,`\
`  sample.nobs ``=`` `[`list`](https://rdrr.io/r/base/list.html)`(``nobs_hongkong``, ``nobs_japan``, ``nobs_korea``)`\
`)`

## Standardized Monte Carlo Confidence Intervals

Standardized Monte Carlo Confidence intervals can be generated by
passing the result of the
[`MC()`](https://jeksterslab.github.io/semmcci/reference/MC.md) function
to the
[`MCStd()`](https://jeksterslab.github.io/semmcci/reference/MCStd.md)
function.

\
`unstd`` ``<-`` `[`MC`](https://jeksterslab.github.io/semmcci/reference/MC.md)`(``lav ``=`` ``fit``, R ``=`` ``20000L``, alpha ``=`` ``0.05``)`\
[`MCStd`](https://jeksterslab.github.io/semmcci/reference/MCStd.md)`(``mc ``=`` ``unstd``, alpha ``=`` ``0.05``)`\
`#> Standardized Monte Carlo Confidence Intervals`\
`#>                est     se     R    2.5%   97.5%`\
`#> gamma1.g1   0.0568 0.0191 20000  0.0189  0.0940`\
`#> gamma2.g1   0.1985 0.0188 20000  0.1619  0.2350`\
`#> gamma3.g1   0.2500 0.0150 20000  0.2202  0.2789`\
`#> Y1~~Y1      0.8215 0.0103 20000  0.8007  0.8412`\
`#> X1~~X1      1.0000 0.0000 20000  1.0000  1.0000`\
`#> X1~~X2      0.6917 0.0077 20000  0.6764  0.7063`\
`#> X1~~X3      0.4702 0.0115 20000  0.4472  0.4920`\
`#> X2~~X2      1.0000 0.0000 20000  1.0000  1.0000`\
`#> X2~~X3      0.4471 0.0119 20000  0.4234  0.4696`\
`#> X3~~X3      1.0000 0.0000 20000  1.0000  1.0000`\
`#> gamma1.g2   0.1390 0.0165 20000  0.1064  0.1713`\
`#> gamma2.g2   0.1792 0.0157 20000  0.1484  0.2099`\
`#> gamma3.g2   0.1688 0.0139 20000  0.1412  0.1958`\
`#> Y1~~Y1.g2   0.8371 0.0087 20000  0.8192  0.8533`\
`#> X1~~X1.g2   1.0000 0.0000 20000  1.0000  1.0000`\
`#> X1~~X2.g2   0.6525 0.0074 20000  0.6377  0.6669`\
`#> X1~~X3.g2   0.5023 0.0097 20000  0.4833  0.5214`\
`#> X2~~X2.g2   1.0000 0.0000 20000  1.0000  1.0000`\
`#> X2~~X3.g2   0.4452 0.0104 20000  0.4244  0.4654`\
`#> X3~~X3.g2   1.0000 0.0000 20000  1.0000  1.0000`\
`#> gamma1.g3   0.0863 0.0169 20000  0.0529  0.1195`\
`#> gamma2.g3   0.2557 0.0162 20000  0.2237  0.2876`\
`#> gamma3.g3   0.2289 0.0139 20000  0.2017  0.2560`\
`#> Y1~~Y1.g3   0.7761 0.0101 20000  0.7558  0.7955`\
`#> X1~~X1.g3   1.0000 0.0000 20000  1.0000  1.0000`\
`#> X1~~X2.g3   0.6580 0.0079 20000  0.6424  0.6733`\
`#> X1~~X3.g3   0.4738 0.0109 20000  0.4522  0.4947`\
`#> X2~~X2.g3   1.0000 0.0000 20000  1.0000  1.0000`\
`#> X2~~X3.g3   0.4353 0.0113 20000  0.4128  0.4572`\
`#> X3~~X3.g3   1.0000 0.0000 20000  1.0000  1.0000`\
`#> gamma1.g12 -0.0821 0.0251 20000 -0.1317 -0.0326`\
`#> gamma1.g13 -0.0294 0.0255 20000 -0.0797  0.0203`\
`#> gamma1.g23  0.0527 0.0235 20000  0.0068  0.0983`\
`#> gamma2.g12  0.0193 0.0245 20000 -0.0289  0.0666`\
`#> gamma2.g13 -0.0572 0.0249 20000 -0.1063 -0.0080`\
`#> gamma2.g23 -0.0765 0.0226 20000 -0.1205 -0.0321`\
`#> gamma3.g12  0.0811 0.0206 20000  0.0408  0.1212`\
`#> gamma3.g13  0.0211 0.0204 20000 -0.0192  0.0603`\
`#> gamma3.g23 -0.0601 0.0198 20000 -0.0988 -0.0211`

## References

Kwan, J. L. Y., & Chan, W. (2011). Comparing standardized coefficients
in structural equation modeling: A model reparameterization approach.
*Behavior Research Methods*, *43*(3), 730–745.
<https://doi.org/10.3758/s13428-011-0088-6>

Kwan, J. L. Y., & Chan, W. (2014). Comparing squared multiple
correlation coefficients using structural equation modeling. *Structural
Equation Modeling: A Multidisciplinary Journal*, *21*(2), 225–238.
<https://doi.org/10.1080/10705511.2014.882673>

Pesigan, I. J. A., & Cheung, S. F. (2024). Monte Carlo confidence
intervals for the indirect effect with missing data. *Behavior Research
Methods*, *56*(3), 1678–1696.
<https://doi.org/10.3758/s13428-023-02114-4>
