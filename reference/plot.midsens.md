# Compare Sensitivity Indices Across Models

Compare sensitivity indices across a `"midsens"` collection.
[`plot()`](https://rdrr.io/r/graphics/plot.default.html) renders via
base graphics, while
[`ggmid()`](https://ryo-asashi.github.io/midr/reference/plot.mid.md)
returns **ggplot2** objects via the `dualplot` engine.

## Usage

``` r
# S3 method for class 'midsens'
plot(
  x,
  type = c("barplot", "dotchart", "series"),
  value = c("total", "structural", "correlative", "hierarchical"),
  theme = NULL,
  terms = NULL,
  max.nterms = 30L,
  vline = TRUE,
  labels = NULL,
  ...
)

# S3 method for class 'midsens'
ggmid(
  object,
  type = c("barplot", "dotchart", "series"),
  value = c("total", "structural", "correlative", "hierarchical"),
  theme = NULL,
  terms = NULL,
  max.nterms = 30L,
  vline = TRUE,
  labels = NULL,
  ...
)
```

## Arguments

- x, object:

  a `"midsens"` collection object.

- type:

  visualization style: `"barplot"` (default), `"dotchart"`, or
  `"series"`.

- value:

  character specifying which sensitivity index to compare: `"total"`
  (default), `"structural"`, `"correlative"`, or `"hierarchical"` (when
  `by = "term"`).

- theme:

  a color theme name or an object coercible to `"colortheme"`. For
  details, see
  [`colortheme::colortheme()`](https://ryo-asashi.github.io/colortheme/reference/colortheme.html).

- terms:

  optional character vector specifying which terms/variables to display.

- max.nterms:

  maximum number of terms to display.

- vline:

  logical. If `TRUE` (default), draws a reference line at zero for
  `"barplot"` and `"dotchart"`.

- labels:

  optional numeric or character vector of model labels.

- ...:

  additional graphical parameters passed to `dualplot`.

## Value

[`plot()`](https://rdrr.io/r/graphics/plot.default.html) returns `NULL`
invisibly.
[`ggmid()`](https://ryo-asashi.github.io/midr/reference/plot.mid.md)
returns a `"ggplot"` object.

## See also

[`eval_sensitivity`](https://ryo-asashi.github.io/midr/reference/eval_sensitivity.md),
[`midlist`](https://ryo-asashi.github.io/midr/reference/midlist.md),
[`plot.midsen`](https://ryo-asashi.github.io/midr/reference/plot.midsen.md)

## Examples

``` r
data(iris, package = "datasets")
mids <- interpret(cbind(Sepal.Length, Sepal.Width) ~ .^2, data = iris, lambda = 1)
#> 'model' not passed: response variable in 'data' is used
sens <- eval_sensitivity(mids, by = "variable")

plot(sens, type = "dotchart", legend = "bottomright")

plot(sens, type = "series", value = "correlative", legend = "bottomleft")


if (requireNamespace("ggplot2", quietly = TRUE)) {
  ggmid(sens, type = "barplot")
}
```
