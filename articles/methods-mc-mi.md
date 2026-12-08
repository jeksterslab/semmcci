# semmcci: Methods (MI)

\
[`library`](https://rdrr.io/r/base/library.html)`(``package ``=`` ``semmcci``)`\
[`library`](https://rdrr.io/r/base/library.html)`(``package ``=`` ``lavaan``)`

## Data

\
[`summary`](https://rdrr.io/r/base/summary.html)`(``object ``=`` ``df``)`\
`#>        X                   M                  Y           `\
`#>  Min.   :-3.199558   Min.   :-3.37128   Min.   :-3.61432  `\
`#>  1st Qu.:-0.632676   1st Qu.:-0.70516   1st Qu.:-0.66921  `\
`#>  Median : 0.028235   Median : 0.02825   Median :-0.04833  `\
`#>  Mean   : 0.002688   Mean   :-0.01992   Mean   :-0.01538  `\
`#>  3rd Qu.: 0.657543   3rd Qu.: 0.65240   3rd Qu.: 0.65293  `\
`#>  Max.   : 3.470910   Max.   : 2.93497   Max.   : 3.09950  `\
`#>  NAs    :100         NAs    :100        NAs    :100`

## Multiple Imputation

Perform the appropriate multiple imputation approach to deal with
missing values. In this example, we impute multivariate missing data
under the normal model.

\
`mi`` ``<-`` ``mice``::`[`mice`](https://amices.org/mice/reference/mice.html)`(`\
`  data ``=`` ``df``,`\
`  method ``=`` ``"norm"``,`\
`  m ``=`` ``100``,`\
`  print ``=`` ``FALSE``,`\
`  seed ``=`` ``42`\
`)`

## Model Specification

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

\
`fit`` ``<-`` ``lavaan``::`[`sem`](https://rdrr.io/pkg/lavaan/man/sem.html)`(``data ``=`` ``df``, model ``=`` ``model``)`

## Monte Carlo Confidence Intervals

\
`unstd`` ``<-`` `[`MCMI`](https://jeksterslab.github.io/semmcci/reference/MCMI.md)`(``lav ``=`` ``fit``, mi ``=`` ``mi``, R ``=`` ``20000L``, alpha ``=`` ``0.05``)`

## Methods

### print

\
[`print`](https://rdrr.io/r/base/print.html)`(``x ``=`` ``unstd``)`\
`#> Monte Carlo Confidence Intervals (Multiple Imputation Estimates)`\
`#>             est     se     R   2.5%  97.5%`\
`#> cp       0.2328 0.0300 20000 0.1738 0.2922`\
`#> b        0.5113 0.0300 20000 0.4527 0.5702`\
`#> a        0.4811 0.0286 20000 0.4254 0.5382`\
`#> X~~X     1.0617 0.0491 20000 0.9665 1.1583`\
`#> Y~~Y     0.5533 0.0273 20000 0.4993 0.6060`\
`#> M~~M     0.7568 0.0362 20000 0.6859 0.8274`\
`#> indirect 0.2460 0.0202 20000 0.2082 0.2869`\
`#> direct   0.2328 0.0300 20000 0.1738 0.2922`\
`#> total    0.4788 0.0290 20000 0.4226 0.5358`

### summary

\
[`summary`](https://rdrr.io/r/base/summary.html)`(``object ``=`` ``unstd``)`\
`#> Monte Carlo Confidence Intervals (Multiple Imputation Estimates)`\
`#>             est     se     R   2.5%  97.5%`\
`#> cp       0.2328 0.0300 20000 0.1738 0.2922`\
`#> b        0.5113 0.0300 20000 0.4527 0.5702`\
`#> a        0.4811 0.0286 20000 0.4254 0.5382`\
`#> X~~X     1.0617 0.0491 20000 0.9665 1.1583`\
`#> Y~~Y     0.5533 0.0273 20000 0.4993 0.6060`\
`#> M~~M     0.7568 0.0362 20000 0.6859 0.8274`\
`#> indirect 0.2460 0.0202 20000 0.2082 0.2869`\
`#> direct   0.2328 0.0300 20000 0.1738 0.2922`\
`#> total    0.4788 0.0290 20000 0.4226 0.5358`

### coef

\
`stats``::`[`coef`](https://rdrr.io/r/stats/coef.html)`(``object ``=`` ``unstd``)`\
`#>        cp         b         a      X~~X      Y~~Y      M~~M  indirect    direct `\
`#> 0.2328242 0.5113353 0.4810732 1.0617011 0.5533052 0.7567771 0.2459664 0.2328242 `\
`#>     total `\
`#> 0.4787907`

### vcov

\
`stats``::`[`vcov`](https://rdrr.io/r/stats/vcov.html)`(``object ``=`` ``unstd``)`\
`#>                     cp             b             a          X~~X          Y~~Y`\
`#> cp        9.009093e-04 -4.726627e-04 -1.431651e-05  2.270433e-05 -2.545417e-05`\
`#> b        -4.726627e-04  8.982333e-04 -2.772684e-05 -4.123405e-05 -2.098933e-05`\
`#> a        -1.431651e-05 -2.772684e-05  8.162059e-04 -2.798051e-05  1.788921e-05`\
`#> X~~X      2.270433e-05 -4.123405e-05 -2.798051e-05  2.410070e-03 -3.048193e-05`\
`#> Y~~Y     -2.545417e-05 -2.098933e-05  1.788921e-05 -3.048193e-05  7.464610e-04`\
`#> M~~M     -1.507731e-05  6.862655e-06 -5.585203e-05  4.311383e-07 -7.719848e-06`\
`#> indirect -2.350198e-04  4.181991e-04  4.045711e-04 -3.426643e-05 -7.757408e-07`\
`#> direct    9.009093e-04 -4.726627e-04 -1.431651e-05  2.270433e-05 -2.545417e-05`\
`#> total     6.658895e-04 -5.446361e-05  3.902546e-04 -1.156210e-05 -2.622991e-05`\
`#>                   M~~M      indirect        direct         total`\
`#> cp       -1.507731e-05 -2.350198e-04  9.009093e-04  6.658895e-04`\
`#> b         6.862655e-06  4.181991e-04 -4.726627e-04 -5.446361e-05`\
`#> a        -5.585203e-05  4.045711e-04 -1.431651e-05  3.902546e-04`\
`#> X~~X      4.311383e-07 -3.426643e-05  2.270433e-05 -1.156210e-05`\
`#> Y~~Y     -7.719848e-06 -7.757408e-07 -2.545417e-05 -2.622991e-05`\
`#> M~~M      1.307211e-03 -2.516012e-05 -1.507731e-05 -4.023743e-05`\
`#> indirect -2.516012e-05  4.092002e-04 -2.350198e-04  1.741804e-04`\
`#> direct   -1.507731e-05 -2.350198e-04  9.009093e-04  6.658895e-04`\
`#> total    -4.023743e-05  1.741804e-04  6.658895e-04  8.400699e-04`

### confint

\
`stats``::`[`confint`](https://rdrr.io/r/stats/confint.html)`(``object ``=`` ``unstd``, level ``=`` ``0.95``)`\
`#>              2.5 %    97.5 %`\
`#> cp       0.1738046 0.2921833`\
`#> b        0.4526545 0.5702085`\
`#> a        0.4254399 0.5382359`\
`#> X~~X     0.9664885 1.1583260`\
`#> Y~~Y     0.4992913 0.6059778`\
`#> M~~M     0.6859190 0.8274369`\
`#> indirect 0.2081631 0.2869337`\
`#> direct   0.1738046 0.2921833`\
`#> total    0.4225966 0.5358184`

## Standardized Monte Carlo Confidence Intervals

\
`fit`` ``<-`` ``lavaan``::`[`sem`](https://rdrr.io/pkg/lavaan/man/sem.html)`(``data ``=`` ``df``, model ``=`` ``model``, fixed.x ``=`` ``FALSE``)`\
`unstd`` ``<-`` `[`MCMI`](https://jeksterslab.github.io/semmcci/reference/MCMI.md)`(``lav ``=`` ``fit``, mi ``=`` ``mi``, R ``=`` ``20000L``, alpha ``=`` ``0.05``)`

\
`std`` ``<-`` `[`MCStd`](https://jeksterslab.github.io/semmcci/reference/MCStd.md)`(``mc ``=`` ``unstd``, alpha ``=`` ``0.05``)`

## Methods

### print

\
[`print`](https://rdrr.io/r/base/print.html)`(``x ``=`` ``std``)`\
`#> Standardized Monte Carlo Confidence Intervals`\
`#>             est     se     R   2.5%  97.5%`\
`#> cp       0.2450 0.0304 20000 0.1805 0.2994`\
`#> b        0.5189 0.0272 20000 0.4595 0.5656`\
`#> a        0.5031 0.0257 20000 0.4441 0.5446`\
`#> X~~X     1.0000 0.0000 20000 1.0000 1.0000`\
`#> Y~~Y     0.5429 0.0248 20000 0.5086 0.6042`\
`#> M~~M     0.7469 0.0254 20000 0.7034 0.8027`\
`#> indirect 0.2610 0.0187 20000 0.2177 0.2914`\
`#> direct   0.2450 0.0304 20000 0.1805 0.2994`\
`#> total    0.5060 0.0260 20000 0.4423 0.5442`

### summary

\
[`summary`](https://rdrr.io/r/base/summary.html)`(``object ``=`` ``std``)`\
`#> Standardized Monte Carlo Confidence Intervals`\
`#>             est     se     R   2.5%  97.5%`\
`#> cp       0.2450 0.0304 20000 0.1805 0.2994`\
`#> b        0.5189 0.0272 20000 0.4595 0.5656`\
`#> a        0.5031 0.0257 20000 0.4441 0.5446`\
`#> X~~X     1.0000 0.0000 20000 1.0000 1.0000`\
`#> Y~~Y     0.5429 0.0248 20000 0.5086 0.6042`\
`#> M~~M     0.7469 0.0254 20000 0.7034 0.8027`\
`#> indirect 0.2610 0.0187 20000 0.2177 0.2914`\
`#> direct   0.2450 0.0304 20000 0.1805 0.2994`\
`#> total    0.5060 0.0260 20000 0.4423 0.5442`

### coef

\
`stats``::`[`coef`](https://rdrr.io/r/stats/coef.html)`(``object ``=`` ``std``)`\
`#>        cp         b         a      X~~X      Y~~Y      M~~M  indirect    direct `\
`#> 0.2449797 0.5188628 0.5030687 1.0000000 0.5428754 0.7469219 0.2610236 0.2449797 `\
`#>     total `\
`#> 0.5060033`

### vcov

\
`stats``::`[`vcov`](https://rdrr.io/r/stats/vcov.html)`(``object ``=`` ``std``)`\
`#>                     cp             b             a          X~~X          Y~~Y`\
`#> cp        9.215764e-04 -5.988029e-04 -5.038028e-06  3.488513e-20 -1.515560e-04`\
`#> b        -5.988029e-04  7.383114e-04 -1.007140e-05 -2.312385e-20 -3.386352e-04`\
`#> a        -5.038028e-06 -1.007140e-05  6.615253e-04 -1.356818e-20 -1.442647e-04`\
`#> X~~X      3.488513e-20 -2.312385e-20 -1.356818e-20  8.584222e-33 -2.365190e-21`\
`#> Y~~Y     -1.515560e-04 -3.386352e-04 -1.442647e-04 -2.365190e-21  6.132975e-04`\
`#> M~~M      4.991266e-06  9.826891e-06 -6.535228e-04  1.191164e-20  1.426720e-04`\
`#> indirect -2.986698e-04  3.599847e-04  3.346522e-04 -1.898322e-20 -2.414371e-04`\
`#> direct    9.215764e-04 -5.988029e-04 -5.038028e-06  3.488513e-20 -1.515560e-04`\
`#> total     6.229065e-04 -2.388182e-04  3.296142e-04  1.590191e-20 -3.929931e-04`\
`#>                   M~~M      indirect        direct         total`\
`#> cp        4.991266e-06 -2.986698e-04  9.215764e-04  6.229065e-04`\
`#> b         9.826891e-06  3.599847e-04 -5.988029e-04 -2.388182e-04`\
`#> a        -6.535228e-04  3.346522e-04 -5.038028e-06  3.296142e-04`\
`#> X~~X      1.191164e-20 -1.898322e-20  3.488513e-20  1.590191e-20`\
`#> Y~~Y      1.426720e-04 -2.414371e-04 -1.515560e-04 -3.929931e-04`\
`#> M~~M      6.464760e-04 -3.306524e-04  4.991266e-06 -3.256611e-04`\
`#> indirect -3.306524e-04  3.503528e-04 -2.986698e-04  5.168302e-05`\
`#> direct    4.991266e-06 -2.986698e-04  9.215764e-04  6.229065e-04`\
`#> total    -3.256611e-04  5.168302e-05  6.229065e-04  6.745896e-04`

### confint

\
`stats``::`[`confint`](https://rdrr.io/r/stats/confint.html)`(``object ``=`` ``std``, level ``=`` ``0.95``)`\
`#>              2.5 %    97.5 %`\
`#> cp       0.1805393 0.2993959`\
`#> b        0.4594736 0.5656338`\
`#> a        0.4441424 0.5446383`\
`#> X~~X     1.0000000 1.0000000`\
`#> Y~~Y     0.5085611 0.6042163`\
`#> M~~M     0.7033692 0.8027375`\
`#> indirect 0.2177360 0.2914326`\
`#> direct   0.1805393 0.2993959`\
`#> total    0.4423275 0.5441840`

## References

Pesigan, I. J. A., & Cheung, S. F. (2024). Monte Carlo confidence
intervals for the indirect effect with missing data. *Behavior Research
Methods*, *56*(3), 1678–1696.
<https://doi.org/10.3758/s13428-023-02114-4>
