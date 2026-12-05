# Extract Submodels and Coefficients from MID Models

[`subset()`](https://rdrr.io/r/base/subset.html) and
[`coef()`](https://rdrr.io/r/stats/coef.html) methods for extracting a
subset of component functions from a fitted MID model (`"mid"` /
`"midrib"`) or a collection of models (`"mids"`).
[`subset()`](https://rdrr.io/r/base/subset.html) returns a lightweight
submodel object, while [`coef()`](https://rdrr.io/r/stats/coef.html)
returns a named list of the fitted intercept and component effect
tables.

## Usage

``` r
# S3 method for class 'mid'
subset(x, terms = NULL, intercept = NULL, ...)

# S3 method for class 'mids'
subset(x, ...)

# S3 method for class 'mid'
coef(object, terms = NULL, intercept = NULL, ...)

# S3 method for class 'midrib'
coef(object, ...)
```

## Arguments

- x, object:

  a fitted model object (`"mid"`, `"midrib"`, or `"mids"` for
  [`subset()`](https://rdrr.io/r/base/subset.html)).

- terms:

  an optional character vector, formula, or
  [`terms`](https://rdrr.io/r/stats/terms.html) object specifying the
  subset of terms (and intercept) to retain or extract. Defaults to all
  terms in the model.

- intercept:

  logical. If `TRUE`, the intercept is preserved or included; if
  `FALSE`, it is zeroed out or omitted. If `NULL` (default), inferred
  from `terms`.

- ...:

  further arguments passed to methods.

## Value

[`subset()`](https://rdrr.io/r/base/subset.html) returns a `"mid"` (or
`"mids"`) object containing only the selected component functions.
[`coef()`](https://rdrr.io/r/stats/coef.html) returns a named list
containing the intercept (if included) and data frames of component
effects (excluding `.density`) for each matched term.

## See also

[`subset`](https://rdrr.io/r/base/subset.html),
[`coef`](https://rdrr.io/r/stats/coef.html),
[`interpret`](https://ryo-asashi.github.io/midr/reference/interpret.md)

## Examples

``` r
data(airquality, package = "datasets")
mid <- interpret(Ozone ~ Wind * Temp, airquality, k = c(5, 3))
#> 'model' not passed: response variable in 'data' is used

# Extract a submodel containing only Wind and Temp
submid <- subset(mid, ~ Wind + Temp)
predict(submid, head(airquality), type = "terms")
#>            Wind      Temp
#> [1,]  -6.207238 -17.22730
#> [2,]  -5.379679 -13.52484
#> [3,]  -8.194402 -11.12544
#> [4,]  -7.308265 -20.35576
#> [5,]  -9.563885 -23.48423
#> [6,] -10.047233 -17.85300
#> attr(,"constant")
#> [1] 42.12931

# Extract component effect tables without the intercept
coef(mid, terms = c("Wind", "Wind:Temp"), intercept = FALSE)
#> $Wind
#>   Wind    .effect
#> 1  2.3  71.874849
#> 2  7.4  -6.207238
#> 3  9.7  -3.034929
#> 4 11.5  -7.308265
#> 5 20.7 -14.719589
#> 
#> $`Wind:Temp`
#>   Wind Temp    .effect
#> 1  2.3   57 -30.239083
#> 2  9.7   57   1.674976
#> 3 20.7   57  11.605728
#> 4  2.3   79  40.582806
#> 5  9.7   79 -10.553185
#> 6 20.7   79   1.461013
#> 7  2.3   97 -57.083655
#> 8  9.7   97  36.099370
#> 9 20.7   97 -42.521129
#> 
```
