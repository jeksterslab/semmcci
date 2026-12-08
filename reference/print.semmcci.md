# Print Method for Object of Class `semmcci`

Print Method for Object of Class `semmcci`

## Usage

``` r
# S3 method for class 'semmcci'
print(x, alpha = NULL, digits = 4, ...)
```

## Arguments

- x:

  an object of class `semmcci`.

- alpha:

  Numeric vector. Significance level \\(\alpha\\). If `alpha = NULL`,
  use the argument `alpha` used in `x`.

- digits:

  Integer indicating the number of decimal places to display.

- ...:

  further arguments.

## Value

Prints a matrix of estimates, standard errors, number of Monte Carlo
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
print(unstd)
#> Monte Carlo Confidence Intervals
#>                       est     se R   0.05%    0.5%    2.5%  97.5%  99.5% 99.95%
#> cp                 0.3486 0.3306 5 -0.1304 -0.1279 -0.1168 0.6625 0.6824 0.6869
#> b                  0.4736 0.0548 5  0.3340  0.3355  0.3424 0.4706 0.4718 0.4721
#> a                  0.3202 0.1222 5  0.2350  0.2361  0.2412 0.5240 0.5290 0.5301
#> cond~~cond         0.2501 0.0199 5  0.2248  0.2251  0.2263 0.2746 0.2756 0.2759
#> reaction~~reaction 1.8843 0.2360 5  1.4673  1.4702  1.4832 2.0575 2.0714 2.0745
#> pmi~~pmi           1.5977 0.1411 5  1.2586  1.2610  1.2718 1.6188 1.6275 1.6294
#> reaction~1         0.6292 0.2850 5  0.5035  0.5066  0.5201 1.1866 1.1969 1.1992
#> pmi~1              5.4269 0.1606 5  5.1809  5.1838  5.1964 5.5870 5.5939 5.5955
#> cond~1             0.4941 0.0426 5  0.3987  0.3989  0.4000 0.4921 0.4925 0.4926
#> indirect           0.1517 0.0440 5  0.1109  0.1112  0.1123 0.2116 0.2133 0.2137
#> direct             0.3486 0.3306 5 -0.1304 -0.1279 -0.1168 0.6625 0.6824 0.6869
#> total              0.5003 0.3538 5 -0.0050 -0.0013  0.0152 0.8432 0.8601 0.8639
print(std)
#> Standardized Monte Carlo Confidence Intervals
#>                       est     se R   0.05%    0.5%    2.5%  97.5%  99.5% 99.95%
#> cp                 0.1148 0.1146 5 -0.0479 -0.0470 -0.0429 0.2263 0.2326 0.2340
#> b                  0.3974 0.0566 5  0.2759  0.2772  0.2831 0.4248 0.4279 0.4286
#> a                  0.1257 0.0473 5  0.0957  0.0963  0.0992 0.2145 0.2179 0.2186
#> cond~~cond         1.0000 0.0000 5  1.0000  1.0000  1.0000 1.0000 1.0000 1.0000
#> reaction~~reaction 0.8174 0.0437 5  0.7687  0.7700  0.7758 0.8792 0.8800 0.8802
#> pmi~~pmi           0.9842 0.0148 5  0.9522  0.9525  0.9538 0.9900 0.9907 0.9908
#> indirect           0.4144 0.0151 5  0.0372  0.0374  0.0381 0.0745 0.0754 0.0756
#> direct             4.2594 0.1146 5 -0.0479 -0.0470 -0.0429 0.2263 0.2326 0.2340
#> total              0.9880 0.1226 5 -0.0019 -0.0006  0.0049 0.2881 0.2932 0.2943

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
print(unstd)
#> Monte Carlo Confidence Intervals (Multiple Imputation Estimates)
#>                       est     se R  0.05%   0.5%   2.5%  97.5%  99.5% 99.95%
#> cp                 0.3063 0.2237 5 0.0722 0.0773 0.0999 0.6300 0.6343 0.6352
#> b                  0.4761 0.0758 5 0.3046 0.3048 0.3059 0.4779 0.4847 0.4862
#> a                  0.4071 0.1820 5 0.3118 0.3140 0.3236 0.7581 0.7664 0.7682
#> cond~~cond         0.2496 0.0215 5 0.2365 0.2366 0.2371 0.2880 0.2910 0.2917
#> reaction~~reaction 1.9340 0.1268 5 1.8177 1.8186 1.8230 2.1049 2.1076 2.1082
#> pmi~~pmi           1.6159 0.1320 5 1.5209 1.5229 1.5320 1.8656 1.8784 1.8813
#> indirect           0.1951 0.1025 5 0.1253 0.1255 0.1265 0.3585 0.3707 0.3734
#> direct             0.3063 0.2237 5 0.0722 0.0773 0.0999 0.6300 0.6343 0.6352
#> total              0.5014 0.2728 5 0.2933 0.2967 0.3116 0.9801 1.0033 1.0085
print(std)
#> Standardized Monte Carlo Confidence Intervals
#>                       est     se R  0.05%   0.5%   2.5%  97.5%  99.5% 99.95%
#> cp                 0.1434 0.0691 5 0.0257 0.0274 0.0348 0.1939 0.1941 0.1941
#> b                  0.3794 0.0499 5 0.2815 0.2815 0.2817 0.3899 0.3931 0.3939
#> a                  0.1215 0.0757 5 0.1182 0.1190 0.1224 0.2888 0.2896 0.2898
#> cond~~cond         1.0000 0.0000 5 1.0000 1.0000 1.0000 1.0000 1.0000 1.0000
#> reaction~~reaction 0.8222 0.0574 5 0.7630 0.7646 0.7717 0.9129 0.9154 0.9160
#> pmi~~pmi           0.9852 0.0320 5 0.9160 0.9161 0.9166 0.9849 0.9858 0.9860
#> indirect           0.0461 0.0302 5 0.0417 0.0418 0.0421 0.1106 0.1135 0.1141
#> direct             0.1434 0.0691 5 0.0257 0.0274 0.0348 0.1939 0.1941 0.1941
#> total              0.1895 0.0782 5 0.1044 0.1054 0.1099 0.3012 0.3068 0.3081
```
