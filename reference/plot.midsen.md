# Plot Sensitivity Indices

Visualize variance-based sensitivity indices for a `"midsen"` object.
[`plot()`](https://rdrr.io/r/graphics/plot.default.html) renders via
base graphics, while
[`ggmid()`](https://ryo-asashi.github.io/midr/reference/plot.mid.md)
returns **ggplot2** objects via the `dualplot` engine.

## Usage

``` r
# S3 method for class 'midsen'
plot(
  x,
  type = c("barplot", "dotchart", "waterfall", "heatmap"),
  theme = NULL,
  terms = NULL,
  max.nterms = 30L,
  vline = TRUE,
  others = "others",
  ...
)

# S3 method for class 'midsen'
ggmid(
  object,
  type = c("barplot", "dotchart", "waterfall", "heatmap"),
  theme = NULL,
  terms = NULL,
  max.nterms = 30L,
  vline = TRUE,
  others = "others",
  ...
)
```

## Arguments

- x, object:

  a `"midsen"` object.

- type:

  visualization style: `"barplot"` (default) or `"dotchart"` for dodged
  `structural` and `correlative` indices, `"waterfall"` for cumulative
  `total` sensitivity, or `"heatmap"` for the term correlation matrix.

- theme:

  a color theme name or an object coercible to `"colortheme"`. For
  details, see
  [`colortheme::colortheme()`](https://ryo-asashi.github.io/colortheme/reference/colortheme.html).

- terms:

  optional character vector specifying which terms/variables to display.

- max.nterms:

  maximum number of terms to display (ignored for `"heatmap"`; for
  `"waterfall"`, remaining terms are aggregated into `others`).

- vline:

  logical. If `TRUE` (default), draws a reference line at zero.

- others:

  character label for the aggregated residual category in `"waterfall"`
  plots (default `"others"`).

- ...:

  additional graphical parameters passed to `dualplot`.

## Value

[`plot()`](https://rdrr.io/r/graphics/plot.default.html) returns `NULL`
invisibly.
[`ggmid()`](https://ryo-asashi.github.io/midr/reference/plot.mid.md)
returns a `"ggplot"` object.

## See also

[`eval_sensitivity`](https://ryo-asashi.github.io/midr/reference/eval_sensitivity.md),
[`plot.midsens`](https://ryo-asashi.github.io/midr/reference/plot.midsens.md)

## Examples

``` r
data(iris, package = "datasets")
mid <- interpret(Sepal.Length ~ (Petal.Length + Petal.Width + Species)^2, data = iris, lambda = 1)
#> 'model' not passed: response variable in 'data' is used
sen <- eval_sensitivity(mid)

plot(sen, type = "barplot", legend = "bottomright")

plot(sen, type = "waterfall", legend = "bottomleft")

plot(sen, type = "heatmap")


if (requireNamespace("ggplot2", quietly = TRUE)) {
  ggmid(sen, type = "dotchart")
}
```
