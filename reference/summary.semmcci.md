# Summary Method for an Object of Class `semmcci`

Summary Method for an Object of Class `semmcci`

## Usage

``` r
# S3 method for class 'semmcci'
summary(object, alpha = NULL, digits = 4, ...)
```

## Arguments

- object:

  Object of class `semmcci`.

- alpha:

  Numeric vector. Significance level \\(\alpha\\). If `alpha = NULL`,
  use the argument `alpha` used in `object`.

- digits:

  Digits to print.

- ...:

  additional arguments.

## Value

Returns a matrix of estimates, standard errors, number of Monte Carlo
replications, and confidence intervals.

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
  R = 5L # use a large value e.g., 20000L for actual research
)

## Standardized Monte Carlo ------------------------------------------------
std <- MCStd(unstd)
summary(unstd)
#> Monte Carlo Confidence Intervals
#>                       est     se R   0.05%    0.5%    2.5%  97.5%  99.5% 99.95%
#> cp                 0.3939 0.2589 5 -0.0805 -0.0761 -0.0567 0.5792 0.5930 0.5961
#> b                  0.4949 0.0699 5  0.3973  0.3979  0.4010 0.5704 0.5753 0.5764
#> a                  0.3994 0.2220 5  0.1467  0.1493  0.1608 0.7116 0.7395 0.7458
#> cond~~cond         0.2480 0.0335 5  0.1996  0.2003  0.2038 0.2830 0.2839 0.2841
#> reaction~~reaction 1.9371 0.2598 5  1.8377  1.8420  1.8615 2.4830 2.4935 2.4959
#> pmi~~pmi           1.8058 0.1597 5  1.9248  1.9249  1.9256 2.2908 2.3035 2.3064
#> reaction~1         0.5087 0.3464 5  0.1300  0.1351  0.1576 0.9779 0.9883 0.9907
#> pmi~1              5.3903 0.2271 5  5.1025  5.1030  5.1050 5.5708 5.5721 5.5724
#> cond~1             0.4584 0.0755 5  0.4282  0.4292  0.4338 0.6163 0.6213 0.6225
#> indirect           0.1977 0.0815 5  0.0719  0.0734  0.0803 0.2873 0.2947 0.2963
#> direct             0.3939 0.2589 5 -0.0805 -0.0761 -0.0567 0.5792 0.5930 0.5961
#> total              0.5916 0.3251 5 -0.0086 -0.0025  0.0246 0.7932 0.7996 0.8011
summary(std)
#> Standardized Monte Carlo Confidence Intervals
#>                       est     se R   0.05%    0.5%    2.5%  97.5%  99.5% 99.95%
#> cp                 0.1249 0.0784 5 -0.0221 -0.0207 -0.0146 0.1810 0.1861 0.1872
#> b                  0.4281 0.0632 5  0.3568  0.3571  0.3581 0.5040 0.5081 0.5090
#> a                  0.1464 0.0724 5  0.0431  0.0444  0.0498 0.2337 0.2413 0.2430
#> cond~~cond         1.0000 0.0000 5  1.0000  1.0000  1.0000 1.0000 1.0000 1.0000
#> reaction~~reaction 0.7855 0.0496 5  0.7318  0.7321  0.7337 0.8430 0.8436 0.8438
#> pmi~~pmi           0.9786 0.0219 5  0.9409  0.9416  0.9446 0.9971 0.9979 0.9981
#> indirect           0.3239 0.0245 5  0.0198  0.0203  0.0225 0.0845 0.0863 0.0867
#> direct             3.9680 0.0784 5 -0.0221 -0.0207 -0.0146 0.1810 0.1861 0.1872
#> total              0.9205 0.0983 5 -0.0023 -0.0003  0.0088 0.2476 0.2509 0.2516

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
  R = 5L # use a large value e.g., 20000L for actual research
)

## Standardized Monte Carlo ------------------------------------------------
std <- MCStd(unstd)
summary(unstd)
#> Monte Carlo Confidence Intervals (Multiple Imputation Estimates)
#>                       est     se R   0.05%    0.5%    2.5%  97.5%  99.5% 99.95%
#> cp                 0.3738 0.3123 5 -0.3547 -0.3461 -0.3079 0.4102 0.4105 0.4106
#> b                  0.4958 0.0617 5  0.5110  0.5113  0.5127 0.6573 0.6617 0.6627
#> a                  0.4070 0.3169 5  0.2526  0.2571  0.2772 1.0614 1.1062 1.1162
#> cond~~cond         0.2485 0.0293 5  0.1915  0.1921  0.1947 0.2695 0.2721 0.2727
#> reaction~~reaction 2.0214 0.2023 5  1.5642  1.5670  1.5796 2.0776 2.0900 2.0928
#> pmi~~pmi           1.7847 0.1747 5  1.7955  1.7963  1.8000 2.2052 2.2161 2.2185
#> indirect           0.1980 0.1618 5  0.1534  0.1557  0.1661 0.5681 0.5857 0.5897
#> direct             0.3738 0.3123 5 -0.3547 -0.3461 -0.3079 0.4102 0.4105 0.4106
#> total              0.5718 0.1692 5  0.2348  0.2383  0.2536 0.6775 0.6876 0.6899
summary(std)
#> Standardized Monte Carlo Confidence Intervals
#>                       est     se R   0.05%    0.5%    2.5%  97.5%  99.5% 99.95%
#> cp                 0.2533 0.0986 5 -0.1154 -0.1126 -0.1004 0.1277 0.1281 0.1282
#> b                  0.3830 0.0408 5  0.4644  0.4650  0.4677 0.5682 0.5705 0.5711
#> a                  0.1575 0.0975 5  0.0891  0.0905  0.0963 0.3390 0.3515 0.3544
#> cond~~cond         1.0000 0.0000 5  1.0000  1.0000  1.0000 1.0000 1.0000 1.0000
#> reaction~~reaction 0.7586 0.0417 5  0.6641  0.6649  0.6683 0.7733 0.7764 0.7771
#> pmi~~pmi           0.9752 0.0459 5  0.8744  0.8759  0.8829 0.9902 0.9917 0.9920
#> indirect           0.0603 0.0553 5  0.0460  0.0465  0.0489 0.1841 0.1904 0.1918
#> direct             0.2533 0.0986 5 -0.1154 -0.1126 -0.1004 0.1277 0.1281 0.1282
#> total              0.3137 0.0538 5  0.0763  0.0770  0.0800 0.2127 0.2166 0.2175
```
