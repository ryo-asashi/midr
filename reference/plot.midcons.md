# Compare Conditional Expectations Across Models

Compare Individual Conditional Expectation (ICE) curves across a
`"midcons"` collection.
[`plot()`](https://rdrr.io/r/graphics/plot.default.html) renders via
base graphics, while
[`ggmid()`](https://ryo-asashi.github.io/midr/reference/plot.mid.md)
returns **ggplot2** objects.

## Usage

``` r
# S3 method for class 'midcons'
plot(
  x,
  type = c("iceplot", "centered", "series"),
  theme = NULL,
  var.alpha = NULL,
  var.linetype = NULL,
  var.linewidth = NULL,
  reference = 1L,
  sample = NULL,
  labels = NULL,
  ...
)

# S3 method for class 'midcons'
ggmid(
  object,
  type = c("iceplot", "centered", "series"),
  theme = NULL,
  var.alpha = NULL,
  var.linetype = NULL,
  var.linewidth = NULL,
  reference = 1L,
  sample = NULL,
  labels = NULL,
  ...
)
```

## Arguments

- x, object:

  a `"midcons"` collection object.

- type:

  visualization style: `"iceplot"` (default), `"centered"`, or
  `"series"`.

- theme:

  a color theme name or an object coercible to `"colortheme"`. For
  details, see
  [`colortheme::colortheme()`](https://ryo-asashi.github.io/colortheme/reference/colortheme.html).

- var.alpha, var.linetype, var.linewidth:

  optional variable names or expressions evaluated in `observed` to map
  aesthetics across curves.

- reference:

  integer index of the grid point used for centering when
  `type = "centered"`.

- sample:

  optional character vector of observation IDs (`.id`) to display.

- labels:

  optional numeric or character vector of model labels.

- ...:

  additional graphical parameters.

## Value

[`plot()`](https://rdrr.io/r/graphics/plot.default.html) returns `NULL`
invisibly.
[`ggmid()`](https://ryo-asashi.github.io/midr/reference/plot.mid.md)
returns a `"ggplot"` object.

## See also

[`eval_conditional`](https://ryo-asashi.github.io/midr/reference/eval_conditional.md),
[`midlist`](https://ryo-asashi.github.io/midr/reference/midlist.md),
[`plot.midcon`](https://ryo-asashi.github.io/midr/reference/plot.midcon.md)

## Examples

``` r
data(iris, package = "datasets")
mids <- interpret(
  cbind(Sepal.Length, Sepal.Width) ~ (Petal.Length + Petal.Width)^2,
  data = iris, lambda = 0.5
)
#> 'model' not passed: response variable in 'data' is used
cons <- eval_conditional(mids, variable = "Petal.Length", data = iris, max.nsamples = 20L)

plot(cons, legend = "topleft")

plot(cons, type = "series")


if (requireNamespace("ggplot2", quietly = TRUE)) {
  ggmid(cons, type = "series")
}
```
