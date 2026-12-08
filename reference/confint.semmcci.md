# Monte Carlo Confidence Intervals for the Parameter Estimates

Monte Carlo Confidence Intervals for the Parameter Estimates

## Usage

``` r
# S3 method for class 'semmcci'
confint(object, parm = NULL, level = 0.95, ...)
```

## Arguments

- object:

  Object of class `semmcci`.

- parm:

  a specification of which parameters are to be given confidence
  intervals, either a vector of numbers or a vector of names. If
  missing, all parameters are considered.

- level:

  the confidence level required.

- ...:

  additional arguments.

## Value

Returns a matrix of confidence intervals.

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
confint(unstd)
#>                         2.5 %    97.5 %
#> cp                  0.3538657 0.8964666
#> b                   0.4753252 0.6768574
#> a                   0.2285841 0.3964583
#> cond~~cond          0.2394329 0.2807350
#> reaction~~reaction  1.5893761 1.9449870
#> pmi~~pmi            1.3696996 1.8515726
#> reaction~1         -0.5232684 0.3926566
#> pmi~1               5.4059487 5.5573873
#> cond~1              0.4271476 0.5594733
#> indirect            0.1103765 0.1946431
#> direct              0.3538657 0.8964666
#> total               0.4993320 1.0837547
confint(std)
#>                         2.5 %     97.5 %
#> cp                 0.12087357 0.28680693
#> b                  0.37567697 0.54179800
#> a                  0.10005455 0.14733800
#> cond~~cond         1.00000000 1.00000000
#> reaction~~reaction 0.67114617 0.77375146
#> pmi~~pmi           0.97812582 0.98998533
#> indirect           0.03771716 0.06112493
#> direct             0.12087357 0.28680693
#> total              0.17053269 0.34147469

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
confint(unstd)
#>                         2.5 %    97.5 %
#> cp                 -0.2014815 0.7194933
#> b                   0.4049211 0.5853535
#> a                   0.4506547 0.8057802
#> cond~~cond          0.1668479 0.2721255
#> reaction~~reaction  1.6770102 2.0736212
#> pmi~~pmi            1.6531792 2.3456695
#> indirect            0.1902099 0.4123090
#> direct             -0.2014815 0.7194933
#> total               0.1399201 1.0648546
confint(std)
#>                          2.5 %    97.5 %
#> cp                 -0.07189675 0.2160682
#> b                   0.37871451 0.5352276
#> a                   0.16092831 0.2694181
#> cond~~cond          1.00000000 1.0000000
#> reaction~~reaction  0.70559647 0.7943038
#> pmi~~pmi            0.92721187 0.9740949
#> indirect            0.06259764 0.1154766
#> direct             -0.07189675 0.2160682
#> total               0.04356199 0.3163160
```
