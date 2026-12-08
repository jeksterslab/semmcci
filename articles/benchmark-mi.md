# Benchmark: Comparing the Monte Carlo Method with Nonparametric Bootstrapping (MI)

We compare the Monte Carlo (MC) method with nonparametric bootstrapping
(NB) using the simple mediation model with missing data using multiple
imputation. One advantage of MC over NB is speed. This is because the
model is only fitted once in MC whereas it is fitted many times in NB.

\
[`library`](https://rdrr.io/r/base/library.html)`(``package ``=`` ``semmcci``)`\
[`library`](https://rdrr.io/r/base/library.html)`(``package ``=`` ``lavaan``)`\
[`library`](https://rdrr.io/r/base/library.html)`(``package ``=`` ``Amelia``)`\
[`library`](https://rdrr.io/r/base/library.html)`(``package ``=`` ``microbenchmark``)`

## Data

\
`n`` ``<-`` ``1000`\
`a`` ``<-`` ``0.50`\
`b`` ``<-`` ``0.50`\
`cp`` ``<-`` ``0.25`\
`s2_em`` ``<-`` ``1`` ``-`` ``a``^``2`\
`s2_ey`` ``<-`` ``1`` ``-`` ``cp``^``2`` ``-`` ``a``^``2`` ``*`` ``b``^``2`` ``-`` ``b``^``2`` ``*`` ``s2_em`` ``-`` ``2`` ``*`` ``cp`` ``*`` ``a`` ``*`` ``b`\
`em`` ``<-`` ``stats``::`[`rnorm`](https://rdrr.io/r/stats/Normal.html)`(``n ``=`` ``n``, mean ``=`` ``0``, sd ``=`` `[`sqrt`](https://rdrr.io/r/base/MathFun.html)`(``x ``=`` ``s2_em``)``)`\
`ey`` ``<-`` ``stats``::`[`rnorm`](https://rdrr.io/r/stats/Normal.html)`(``n ``=`` ``n``, mean ``=`` ``0``, sd ``=`` `[`sqrt`](https://rdrr.io/r/base/MathFun.html)`(``x ``=`` ``s2_ey``)``)`\
`X`` ``<-`` ``stats``::`[`rnorm`](https://rdrr.io/r/stats/Normal.html)`(``n ``=`` ``n``)`\
`M`` ``<-`` ``a`` ``*`` ``X`` ``+`` ``em`\
`Y`` ``<-`` ``cp`` ``*`` ``X`` ``+`` ``b`` ``*`` ``M`` ``+`` ``ey`\
`df`` ``<-`` `[`data.frame`](https://rdrr.io/r/base/data.frame.html)`(``X``, ``M``, ``Y``)`\
\
`# Create data set with missing values.`\
\
`miss`` ``<-`` `[`sample`](https://rdrr.io/r/base/sample.html)`(``x ``=`` ``1``:`[`dim`](https://rdrr.io/r/base/dim.html)`(``x ``=`` ``df``)``[``1``]``, size ``=`` ``300``)`\
`df``[``miss``[``1``:``100``]``, ``"X"``]`` ``<-`` ``NA`\
`df``[``miss``[``101``:``200``]``, ``"M"``]`` ``<-`` ``NA`\
`df``[``miss``[``201``:``300``]``, ``"Y"``]`` ``<-`` ``NA`

## Multiple Imputation

Perform the appropriate multiple imputation approach to deal with
missing values. In this example, we impute multivariate missing data
under the normal model.

\
`mi`` ``<-`` ``Amelia``::`[`amelia`](https://rdrr.io/pkg/Amelia/man/amelia.html)`(`\
`  x ``=`` ``df``,`\
`  m ``=`` ``5L``,`\
`  p2s ``=`` ``0`\
`)`

## Model Specification

The indirect effect is defined by the product of the slopes of paths `X`
to `M` labeled as `a` and `M` to `Y` labeled as `b`. In this example, we
are interested in the confidence intervals of `indirect` defined as the
product of `a` and `b` using the `:=` operator in the `lavaan` model
syntax.

\
`model`` ``<-`` ``"`\
`  Y ~ cp * X + b * M`\
`  M ~ a * X`\
`  X ~~ X`\
`  indirect := a * b`\
`  direct := cp`\
`  total := cp + (a * b)`\
`"`

## Model Fitting

We can now fit the model using the
[`sem()`](https://rdrr.io/pkg/lavaan/man/sem.html) function from
`lavaan`. We do not need to deal with missing values in this stage.

\
`fit`` ``<-`` ``lavaan``::`[`sem`](https://rdrr.io/pkg/lavaan/man/sem.html)`(``data ``=`` ``df``, model ``=`` ``model``)`

## Monte Carlo Confidence Intervals (Multiple Imputation)

The `fit` `lavaan` object and `mi` `mids` object can then be passed to
the [`MCMI()`](https://jeksterslab.github.io/semmcci/reference/MCMI.md)
function from `semmcci` to generate Monte Carlo confidence intervals
using multiple imputation as described in Pesigan and Cheung (2024).

\
[`MCMI`](https://jeksterslab.github.io/semmcci/reference/MCMI.md)`(``lav ``=`` ``fit``, R ``=`` ``100L``, alpha ``=`` ``0.05``, mi ``=`` ``mi``)`\
`#> Monte Carlo Confidence Intervals (Multiple Imputation Estimates)`\
`#>             est     se   R   2.5%  97.5%`\
`#> cp       0.2274 0.0299 100 0.1666 0.2831`\
`#> b        0.5192 0.0336 100 0.4607 0.5899`\
`#> a        0.4790 0.0305 100 0.4194 0.5309`\
`#> X~~X     1.0613 0.0392 100 0.9914 1.1276`\
`#> Y~~Y     0.5439 0.0278 100 0.4986 0.6041`\
`#> M~~M     0.7642 0.0406 100 0.6699 0.8271`\
`#> indirect 0.2486 0.0213 100 0.2155 0.2889`\
`#> direct   0.2274 0.0299 100 0.1666 0.2831`\
`#> total    0.4760 0.0257 100 0.4225 0.5207`

## Nonparametric Bootstrap Confidence Intervals (Multiple Imputation)

Nonparametric bootstrap confidence intervals can be generated in
`bmemLavaan` using the following.

\
[`summary`](https://rdrr.io/r/base/summary.html)`(`\
`  object ``=`` ``bmemLavaan``::`[`bmem`](https://rdrr.io/pkg/bmemLavaan/man/bmem.html)`(``data ``=`` ``df``, model ``=`` ``model``, method ``=`` ``"mi"``, boot ``=`` ``100L``, m ``=`` ``5L``)`\
`)`\
`#> `\
`#> Estimate method:                          multiple imputation`\
`#> Sample size:                              1000      `\
`#> Number of request bootstrap draws:        100       `\
`#> Number of successful bootstrap draws:     100       `\
`#> Type of confidence interval:              perc`\
`#> `\
`#> Values of statistics:`\
`#> `\
`#>                      Value      SE      2.5%     97.5%`\
`#>   chisq               0.000    0.000    0.000    0.000   `\
`#>   GFI                 1.000    0.000    1.000    1.000   `\
`#>   AGFI                NA       NA       NA       NA      `\
`#>   RMSEA               0.000    0.000    0.000    0.000   `\
`#>   NFI                 1.000    0.000    1.000    1.000   `\
`#>   NNFI                1.000    0.000    1.000    1.000   `\
`#>   CFI                 1.000    0.000    1.000    1.000   `\
`#>   BIC                 7742.967 81.777   7575.258 7857.675`\
`#>   SRMR                0.000    0.000    0.000    0.000   `\
`#> `\
`#> Estimation of parameters:`\
`#> `\
`#>                      Estimate   SE      2.5%     97.5%`\
`#> Regressions:`\
`#>   Y ~`\
`#>     X        (cp)     0.234    0.030    0.176    0.296`\
`#>     M         (b)     0.513    0.032    0.460    0.570`\
`#>   M ~`\
`#>     X         (a)     0.476    0.030    0.426    0.540`\
`#> `\
`#> Variances:`\
`#>     X                 1.057    0.046    0.950    1.144`\
`#>     Y                 0.556    0.027    0.488    0.600`\
`#>     M                 0.755    0.035    0.684    0.813`\
`#> `\
`#> `\
`#> `\
`#> Defined parameters:`\
`#>     a*b    (indr)     0.244    0.020    0.206    0.285`\
`#>     cp     (drct)     0.234    0.030    0.176    0.296`\
`#>     cp+(*) (totl)     0.479    0.030    0.428    0.539`

## Benchmark

### Arguments

| Variables | Values | Notes                               |
|:----------|:-------|:------------------------------------|
| R         | 100    | Number of Monte Carlo replications. |
| B         | 100    | Number of bootstrap samples.        |
| m         | 5      | Number of imputations.              |

## Benchmark

\
`benchmark_mi_01`` ``<-`` `[`microbenchmark`](https://rdrr.io/pkg/microbenchmark/man/microbenchmark.html)`(`\
`  MC ``=`` ``{`\
`    ``fit`` ``<-`` ``lavaan``::`[`sem`](https://rdrr.io/pkg/lavaan/man/sem.html)`(`\
`      data ``=`` ``df``,`\
`      model ``=`` ``model`\
`    ``)`\
`    ``mi`` ``<-`` ``Amelia``::`[`amelia`](https://rdrr.io/pkg/Amelia/man/amelia.html)`(`\
`      x ``=`` ``df``,`\
`      m ``=`` ``m``,`\
`      p2s ``=`` ``0`\
`    ``)`\
`    `[`MCMI`](https://jeksterslab.github.io/semmcci/reference/MCMI.md)`(`\
`      lav ``=`` ``fit``,`\
`      R ``=`` ``R``,`\
`      decomposition ``=`` ``"chol"``,`\
`      pd ``=`` ``FALSE``,`\
`      mi ``=`` ``mi`\
`    ``)`\
`  ``}``,`\
`  NB ``=`` ``bmemLavaan``::`[`bmem`](https://rdrr.io/pkg/bmemLavaan/man/bmem.html)`(`\
`    data ``=`` ``df``,`\
`    model ``=`` ``model``,`\
`    method ``=`` ``"mi"``,`\
`    boot ``=`` ``B``,`\
`    m ``=`` ``m`\
`  ``)``,`\
`  times ``=`` ``10`\
`)`

### Summary of Benchmark Results

\
[`summary`](https://rdrr.io/r/base/summary.html)`(``object ``=`` ``benchmark_mi_01``, unit ``=`` ``"ms"``)`\
`#>   expr        min         lq       mean     median         uq        max neval`\
`#> 1   MC   137.1747   138.4433   144.5363   144.0946   149.1522   152.8315    10`\
`#> 2   NB 14347.4181 14497.3090 14606.3469 14642.7338 14733.9877 14751.9998    10`

### Summary of Benchmark Results Relative to the Faster Method

\
[`summary`](https://rdrr.io/r/base/summary.html)`(``object ``=`` ``benchmark_mi_01``, unit ``=`` ``"relative"``)`\
`#>   expr      min       lq     mean   median       uq      max neval`\
`#> 1   MC   1.0000   1.0000   1.0000   1.0000  1.00000  1.00000    10`\
`#> 2   NB 104.5923 104.7166 101.0566 101.6189 98.78494 96.52459    10`

## Plot

![](fig-vignettes-benchmark-unnamed-chunk-17-1.png)

## Benchmark - Monte Carlo Method with Precalculated Estimates and Multiple Imputation

\
`fit`` ``<-`` ``lavaan``::`[`sem`](https://rdrr.io/pkg/lavaan/man/sem.html)`(`\
`  data ``=`` ``df``,`\
`  model ``=`` ``model`\
`)`\
`mi`` ``<-`` ``Amelia``::`[`amelia`](https://rdrr.io/pkg/Amelia/man/amelia.html)`(`\
`  x ``=`` ``df``,`\
`  m ``=`` ``m``,`\
`  p2s ``=`` ``0`\
`)`\
`benchmark_mi_02`` ``<-`` `[`microbenchmark`](https://rdrr.io/pkg/microbenchmark/man/microbenchmark.html)`(`\
`  MC ``=`` `[`MCMI`](https://jeksterslab.github.io/semmcci/reference/MCMI.md)`(`\
`    lav ``=`` ``fit``,`\
`    R ``=`` ``R``,`\
`    decomposition ``=`` ``"chol"``,`\
`    pd ``=`` ``FALSE``,`\
`    mi ``=`` ``mi`\
`  ``)``,`\
`  NB ``=`` ``bmemLavaan``::`[`bmem`](https://rdrr.io/pkg/bmemLavaan/man/bmem.html)`(`\
`    data ``=`` ``df``,`\
`    model ``=`` ``model``,`\
`    method ``=`` ``"mi"``,`\
`    boot ``=`` ``B``,`\
`    m ``=`` ``m`\
`  ``)``,`\
`  times ``=`` ``10`\
`)`

### Summary of Benchmark Results

\
[`summary`](https://rdrr.io/r/base/summary.html)`(``object ``=`` ``benchmark_mi_02``, unit ``=`` ``"ms"``)`\
`#>   expr        min         lq       mean     median         uq        max neval`\
`#> 1   MC   100.7467   102.0983   106.3715   105.8264   109.4903   112.0651    10`\
`#> 2   NB 14242.9907 14489.8790 14613.9733 14642.6666 14756.4080 14796.4993    10`

### Summary of Benchmark Results Relative to the Faster Method

\
[`summary`](https://rdrr.io/r/base/summary.html)`(``object ``=`` ``benchmark_mi_02``, unit ``=`` ``"relative"``)`\
`#>   expr      min       lq     mean   median       uq      max neval`\
`#> 1   MC   1.0000   1.0000   1.0000   1.0000   1.0000   1.0000    10`\
`#> 2   NB 141.3742 141.9209 137.3861 138.3649 134.7737 132.0349    10`

## Plot

![](fig-vignettes-benchmark-unnamed-chunk-22-1.png)

## References

Pesigan, I. J. A., & Cheung, S. F. (2024). Monte Carlo confidence
intervals for the indirect effect with missing data. *Behavior Research
Methods*, *56*(3), 1678–1696.
<https://doi.org/10.3758/s13428-023-02114-4>
