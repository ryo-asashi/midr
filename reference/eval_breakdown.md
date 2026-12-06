# Evaluate Prediction Breakdowns

`eval_breakdown()` calculates the contribution of each component
function (or each variable when `by = "variable"`) of a fitted model to
one or more predictions.

## Usage

``` r
eval_breakdown(object, ...)

# S3 method for class 'mid'
eval_breakdown(
  object,
  data = NULL,
  rows = NULL,
  sort = TRUE,
  by = c("term", "variable"),
  ...
)

# S3 method for class 'mids'
eval_breakdown(
  object,
  data = NULL,
  rows = NULL,
  sort = TRUE,
  by = c("term", "variable"),
  ...
)
```

## Arguments

- object:

  a `"mid"` or `"mids"` object.

- ...:

  additional arguments passed to methods.

- data:

  a data.frame containing one or more observations. Extracted
  automatically from `object` when omitted.

- rows:

  optional row index/name (or vector of indices/names for a single
  `"mid"` object) selecting observation(s) from `data`. If omitted and
  `data` has multiple rows, only the first observation is used.

- sort:

  logical. If `TRUE` (default), sorts contributions by descending
  absolute magnitude.

- by:

  character: `"term"` (default) for component-term breakdown or
  `"variable"` for variable-level breakdown (splitting interactions
  equally).

## Value

For a single observation, an object of class `"midbrk"` containing
`breakdown`, `data`, `intercept`, `prediction`, and `by` (plus
`linear.predictor` when a link function is present). For a `"mids"`
collection or a `"mid"` object with multiple `rows` selections, a
collection of class `c("midbrks", "midlist")`.

## Details

For a target observation \\\mathbf{x}\\, the linear predictor is
decomposed into the intercept and individual component contributions:

\$\$g(\mathbf{x}) = g\_\emptyset + \sum\_{j} g_j(x_j) + \sum\_{j\<k}
g\_{jk}(x_j, x_k)\$\$

When `by = "variable"`, each main effect is attributed to its variable
and each interaction effect is split equally among its constituent
variables. For a single `"mid"` object, passing multiple indices or row
names to `rows` returns a `c("midbrks", "midlist")` collection for
comparing breakdowns across observations.

## See also

[`interpret`](https://ryo-asashi.github.io/midr/reference/interpret.md),
[`plot.midbrk`](https://ryo-asashi.github.io/midr/reference/plot.midbrk.md),
[`plot.midbrks`](https://ryo-asashi.github.io/midr/reference/plot.midbrks.md)

## Examples

``` r
data(mtcars, package = "datasets")
mid <- interpret(mpg ~ (wt + hp + cyl)^2, data = mtcars, lambda = 0.5)
#> 'model' not passed: response variable in 'data' is used

eval_breakdown(mid, data = mtcars, rows = "Toyota Corolla")
#> 
#> Prediction Breakdown by Term
#> 
#> Intercept: 20.091
#> 
#> Prediction: 32.603
#> 
#> Breakdown of Effects:
#>     term      effect order
#> 1     wt  6.19808601     1
#> 2     hp  6.16098316     1
#> 3    cyl  0.16109632     1
#> 4  wt:hp -0.00702464     2
#> 5 hp:cyl -0.00070005     2
#> 6 wt:cyl -0.00048503     2
eval_breakdown(mid, data = mtcars, rows = "Toyota Corolla", by = "variable")
#> 
#> Prediction Breakdown by Variable
#> 
#> Intercept: 20.091
#> 
#> Prediction: 32.603
#> 
#> Breakdown of Effects:
#>   term effect
#> 1   wt 6.1943
#> 2   hp 6.1571
#> 3  cyl 0.1605
eval_breakdown(mid, data = mtcars, rows = c("Toyota Corolla", "Mazda RX4", "Maserati Bora"))
#> 
#> Prediction Breakdowns by Term (3 Predictions)
#> 
#> Intercept: 20.091, 20.091, 20.091
#> 
#> Prediction: 32.603, 21.525, 14.617
#> 
#> Breakdown of Effects:
#>     term Toyota Corolla Mazda RX4 Maserati Bora
#> 1     wt     6.19808601 0.2491134    -2.0822603
#> 2     hp     6.16098316 1.1557706    -3.2884270
#> 3    cyl     0.16109632 0.0121498    -0.1326506
#> 4  wt:hp    -0.00702464 0.0035497     0.0301591
#> 5 hp:cyl    -0.00070005 0.0080544    -0.0093591
#> 6 wt:cyl    -0.00048503 0.0058454     0.0088809
```
