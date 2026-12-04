# Parameter Estimates

Parameter Estimates

## Usage

``` r
# S3 method for class 'semmcci'
coef(object, ...)
```

## Arguments

- object:

  Object of class `semmcci`.

- ...:

  additional arguments.

## Value

Returns a vector of parameter estimates.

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
coef(unstd)
#>                 cp                  b                  a         cond~~cond 
#>          0.4825790          0.5000233          0.3843113          0.2497106 
#> reaction~~reaction           pmi~~pmi         reaction~1              pmi~1 
#>          1.8657591          1.7962552          0.4723011          5.4092338 
#>             cond~1           indirect             direct              total 
#>          0.4776958          0.1921646          0.4825790          0.6747436 
coef(std)
#>                 cp                  b                  a         cond~~cond 
#>         0.15474375         0.43442404         0.14184181         1.00000000 
#> reaction~~reaction           pmi~~pmi         reaction~1              pmi~1 
#>         0.76825966         0.97988090         0.30307154         3.99519871 
#>             cond~1           indirect             direct              total 
#>         0.95594500         0.06161949         0.15474375         0.21636324 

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
coef(unstd)
#>                 cp                  b                  a         cond~~cond 
#>          0.4356506          0.5049010          0.3862367          0.2491374 
#> reaction~~reaction           pmi~~pmi           indirect             direct 
#>          1.9354995          1.7175419          0.1926343          0.4356506 
#>              total 
#>          0.6282849 
coef(std)
#>                 cp                  b                  a         cond~~cond 
#>         0.15708160         0.43593020         0.12143901         1.00000000 
#> reaction~~reaction           pmi~~pmi           indirect             direct 
#>         0.76865877         0.98525257         0.05293893         0.15708160 
#>              total 
#>         0.21002053 
```
