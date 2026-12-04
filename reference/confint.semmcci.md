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
#>                          2.5 %    97.5 %
#> cp                  0.02774848 0.5261687
#> b                   0.45101168 0.6386905
#> a                   0.22328710 0.7135359
#> cond~~cond          0.23791593 0.2771390
#> reaction~~reaction  1.55749382 1.8470889
#> pmi~~pmi            1.55174976 1.8682923
#> reaction~1         -0.38219027 0.6998680
#> pmi~1               5.27369331 5.6770453
#> cond~1              0.48297362 0.5581554
#> indirect            0.11382034 0.4197356
#> direct              0.02774848 0.5261687
#> total               0.30135067 0.6762906
confint(std)
#>                          2.5 %    97.5 %
#> cp                 0.009342401 0.1832798
#> b                  0.426860703 0.5464581
#> a                  0.084892424 0.2827325
#> cond~~cond         1.000000000 1.0000000
#> reaction~~reaction 0.680603455 0.8108228
#> pmi~~pmi           0.919604653 0.9925842
#> indirect           0.039026008 0.1382257
#> direct             0.009342401 0.1832798
#> total              0.108428927 0.2267135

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
#> cp                 -0.1703289 0.7490920
#> b                   0.4767762 0.6377176
#> a                   0.3801135 0.7804646
#> cond~~cond          0.2359548 0.3322783
#> reaction~~reaction  1.5321497 1.8759431
#> pmi~~pmi            1.2167277 2.0483947
#> indirect            0.2352656 0.4336015
#> direct             -0.1703289 0.7490920
#> total               0.1612950 1.0891339
confint(std)
#>                          2.5 %    97.5 %
#> cp                 -0.05387511 0.2538038
#> b                   0.40957882 0.4955403
#> a                   0.15820009 0.3772802
#> cond~~cond          1.00000000 1.0000000
#> reaction~~reaction  0.67312495 0.7851384
#> pmi~~pmi            0.85610209 0.9746825
#> indirect            0.07809895 0.1710607
#> direct             -0.05387511 0.2538038
#> total               0.05540117 0.3690106
```
