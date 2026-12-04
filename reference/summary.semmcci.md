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
#> cp                 0.3939 0.2296 5  0.1193  0.1207  0.1272 0.6734 0.7055 0.7127
#> b                  0.4949 0.1235 5  0.2983  0.2989  0.3017 0.5962 0.6079 0.6105
#> a                  0.3994 0.3259 5 -0.0307 -0.0243  0.0044 0.8356 0.8691 0.8767
#> cond~~cond         0.2480 0.0434 5  0.1773  0.1779  0.1806 0.2807 0.2818 0.2820
#> reaction~~reaction 1.9371 0.2653 5  1.6878  1.6879  1.6884 2.2480 2.2609 2.2638
#> pmi~~pmi           1.8058 0.1352 5  1.4293  1.4307  1.4369 1.7667 1.7768 1.7791
#> reaction~1         0.5087 0.5499 5  0.0154  0.0232  0.0577 1.4183 1.4546 1.4627
#> pmi~1              5.3903 0.1698 5  5.3819  5.3827  5.3863 5.7771 5.7909 5.7940
#> cond~1             0.4584 0.0264 5  0.4287  0.4291  0.4309 0.4906 0.4909 0.4909
#> indirect           0.1977 0.1192 5 -0.0139 -0.0115 -0.0009 0.2779 0.2794 0.2797
#> direct             0.3939 0.2296 5  0.1193  0.1207  0.1272 0.6734 0.7055 0.7127
#> total              0.5916 0.2224 5  0.2980  0.2995  0.3061 0.8270 0.8578 0.8647
summary(std)
#> Standardized Monte Carlo Confidence Intervals
#>                       est     se R   0.05%    0.5%    2.5%  97.5%  99.5% 99.95%
#> cp                 0.1249 0.0701 5  0.0450  0.0452  0.0456 0.2075 0.2168 0.2189
#> b                  0.4281 0.0769 5  0.2835  0.2837  0.2848 0.4645 0.4717 0.4733
#> a                  0.1464 0.1234 5 -0.0120 -0.0095  0.0012 0.3152 0.3299 0.3332
#> cond~~cond         1.0000 0.0000 5  1.0000  1.0000  1.0000 1.0000 1.0000 1.0000
#> reaction~~reaction 0.7855 0.0639 5  0.7660  0.7663  0.7678 0.9029 0.9031 0.9031
#> pmi~~pmi           0.9786 0.0442 5  0.8889  0.8905  0.8976 0.9984 0.9996 0.9998
#> indirect           0.3239 0.0386 5 -0.0046 -0.0038 -0.0002 0.0962 0.0984 0.0989
#> direct             3.9680 0.0701 5  0.0450  0.0452  0.0456 0.2075 0.2168 0.2189
#> total              0.9205 0.0655 5  0.0981  0.0985  0.1004 0.2537 0.2634 0.2656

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
#>                       est     se R  0.05%   0.5%   2.5%  97.5%  99.5% 99.95%
#> cp                 0.3738 0.1028 5 0.4574 0.4575 0.4580 0.6748 0.6810 0.6824
#> b                  0.4958 0.0748 5 0.4274 0.4278 0.4297 0.5940 0.5965 0.5971
#> a                  0.4070 0.1717 5 0.3281 0.3323 0.3510 0.7865 0.7994 0.8023
#> cond~~cond         0.2485 0.0220 5 0.1956 0.1959 0.1973 0.2466 0.2466 0.2466
#> reaction~~reaction 2.0214 0.4780 5 1.8962 1.9012 1.9234 3.0778 3.1452 3.1604
#> pmi~~pmi           1.7847 0.2275 5 1.4186 1.4215 1.4343 1.9620 1.9700 1.9718
#> indirect           0.1980 0.0711 5 0.1958 0.1968 0.2014 0.3607 0.3623 0.3626
#> direct             0.3738 0.1028 5 0.4574 0.4575 0.4580 0.6748 0.6810 0.6824
#> total              0.5718 0.1153 5 0.6597 0.6624 0.6745 0.9411 0.9415 0.9416
summary(std)
#> Standardized Monte Carlo Confidence Intervals
#>                       est     se R  0.05%   0.5%   2.5%  97.5%  99.5% 99.95%
#> cp                 0.2533 0.0268 5 0.1199 0.1202 0.1216 0.1871 0.1907 0.1915
#> b                  0.3830 0.0699 5 0.3348 0.3354 0.3376 0.4820 0.4822 0.4822
#> a                  0.1575 0.0623 5 0.1055 0.1075 0.1160 0.2685 0.2720 0.2728
#> cond~~cond         1.0000 0.0000 5 1.0000 1.0000 1.0000 1.0000 1.0000 1.0000
#> reaction~~reaction 0.7586 0.0508 5 0.7171 0.7175 0.7196 0.8239 0.8239 0.8239
#> pmi~~pmi           0.9752 0.0229 5 0.9256 0.9260 0.9277 0.9855 0.9882 0.9888
#> indirect           0.0603 0.0239 5 0.0506 0.0510 0.0526 0.1098 0.1106 0.1107
#> direct             0.2533 0.0268 5 0.1199 0.1202 0.1216 0.1871 0.1907 0.1915
#> total              0.3137 0.0358 5 0.1706 0.1716 0.1762 0.2615 0.2625 0.2627
```
