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
#> cp                 0.3486 0.1388 5 -0.0789 -0.0781 -0.0743 0.2494 0.2580 0.2599
#> b                  0.4736 0.1219 5  0.3355  0.3364  0.3402 0.6184 0.6228 0.6238
#> a                  0.3202 0.1092 5  0.2227  0.2230  0.2241 0.4627 0.4676 0.4686
#> cond~~cond         0.2501 0.0386 5  0.2026  0.2031  0.2054 0.3012 0.3045 0.3052
#> reaction~~reaction 1.8843 0.1430 5  1.7420  1.7435  1.7502 2.0859 2.0920 2.0934
#> pmi~~pmi           1.5977 0.1852 5  1.4546  1.4569  1.4669 1.9143 1.9240 1.9262
#> reaction~1         0.6292 0.7265 5 -0.1347 -0.1233 -0.0725 1.6519 1.6753 1.6806
#> pmi~1              5.4269 0.0866 5  5.2232  5.2243  5.2293 5.4317 5.4339 5.4344
#> cond~1             0.4941 0.0230 5  0.4774  0.4777  0.4791 0.5346 0.5359 0.5361
#> indirect           0.1517 0.0496 5  0.0855  0.0866  0.0916 0.2156 0.2183 0.2189
#> direct             0.3486 0.1388 5 -0.0789 -0.0781 -0.0743 0.2494 0.2580 0.2599
#> total              0.5003 0.1616 5  0.0067  0.0100  0.0244 0.4308 0.4425 0.4451
print(std)
#> Standardized Monte Carlo Confidence Intervals
#>                       est     se R   0.05%    0.5%    2.5%  97.5%  99.5% 99.95%
#> cp                 0.1148 0.0472 5 -0.0305 -0.0301 -0.0285 0.0843 0.0881 0.0890
#> b                  0.3974 0.0883 5  0.3155  0.3157  0.3165 0.5001 0.5010 0.5012
#> a                  0.1257 0.0400 5  0.0790  0.0794  0.0812 0.1712 0.1717 0.1718
#> cond~~cond         1.0000 0.0000 5  1.0000  1.0000  1.0000 1.0000 1.0000 1.0000
#> reaction~~reaction 0.8174 0.0715 5  0.7439  0.7443  0.7456 0.8951 0.8951 0.8952
#> pmi~~pmi           0.9842 0.0102 5  0.9705  0.9705  0.9707 0.9934 0.9937 0.9938
#> indirect           0.4144 0.0144 5  0.0330  0.0332  0.0337 0.0655 0.0657 0.0657
#> direct             4.2594 0.0472 5 -0.0305 -0.0301 -0.0285 0.0843 0.0881 0.0890
#> total              0.9880 0.0549 5  0.0026  0.0035  0.0078 0.1468 0.1514 0.1524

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
#>                       est     se R   0.05%    0.5%    2.5%  97.5%  99.5% 99.95%
#> cp                 0.3063 0.1643 5  0.3422  0.3437  0.3502 0.7356 0.7455 0.7477
#> b                  0.4761 0.0541 5  0.3820  0.3825  0.3844 0.5049 0.5066 0.5070
#> a                  0.4071 0.2525 5 -0.1564 -0.1506 -0.1250 0.4466 0.4512 0.4523
#> cond~~cond         0.2496 0.0197 5  0.2091  0.2096  0.2116 0.2620 0.2637 0.2641
#> reaction~~reaction 1.9340 0.1997 5  1.6133  1.6197  1.6480 2.0841 2.0845 2.0846
#> pmi~~pmi           1.6159 0.0970 5  1.4496  1.4512  1.4583 1.6837 1.6852 1.6855
#> indirect           0.1951 0.1088 5 -0.0597 -0.0571 -0.0457 0.1904 0.1907 0.1908
#> direct             0.3063 0.1643 5  0.3422  0.3437  0.3502 0.7356 0.7455 0.7477
#> total              0.5014 0.2480 5  0.2827  0.2886  0.3150 0.9257 0.9361 0.9385
print(std)
#> Standardized Monte Carlo Confidence Intervals
#>                       est     se R   0.05%    0.5%    2.5%  97.5%  99.5% 99.95%
#> cp                 0.1434 0.0483 5  0.1186  0.1187  0.1196 0.2228 0.2234 0.2236
#> b                  0.3794 0.0375 5  0.3109  0.3118  0.3157 0.4074 0.4092 0.4096
#> a                  0.1215 0.0999 5 -0.0666 -0.0644 -0.0544 0.1741 0.1763 0.1768
#> cond~~cond         1.0000 0.0000 5  1.0000  1.0000  1.0000 1.0000 1.0000 1.0000
#> reaction~~reaction 0.8222 0.0469 5  0.7747  0.7750  0.7765 0.8871 0.8928 0.8941
#> pmi~~pmi           0.9852 0.0122 5  0.9687  0.9689  0.9696 0.9966 0.9967 0.9967
#> indirect           0.0461 0.0354 5 -0.0207 -0.0199 -0.0164 0.0630 0.0635 0.0637
#> direct             0.1434 0.0483 5  0.1186  0.1187  0.1196 0.2228 0.2234 0.2236
#> total              0.1895 0.0761 5  0.0979  0.0995  0.1066 0.2805 0.2806 0.2806
```
