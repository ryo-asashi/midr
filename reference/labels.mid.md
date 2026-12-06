# Extract and Filter Term Labels

S3 methods for [`labels()`](https://rdrr.io/r/base/labels.html) to
extract and optionally filter model term labels from a fitted `"mid"`
object or post-hoc evaluation objects (`"midimp"`, `"midcon"`,
`"midbrk"`, or `"midsen"`).

## Usage

``` r
# S3 method for class 'mid'
labels(object, require = NULL, remove = NULL, order = NULL, ...)

# S3 method for class 'midimp'
labels(object, require = NULL, remove = NULL, order = NULL, ...)

# S3 method for class 'midcon'
labels(object, require = NULL, remove = NULL, order = NULL, ...)

# S3 method for class 'midbrk'
labels(object, require = NULL, remove = NULL, order = NULL, ...)

# S3 method for class 'midsen'
labels(object, require = NULL, remove = NULL, order = NULL, ...)
```

## Arguments

- object:

  a `"mid"`, `"midimp"`, `"midcon"`, `"midbrk"`, or `"midsen"` object.

- require:

  optional character vector of variable names; only terms involving at
  least one of these variables are retained.

- remove:

  optional character vector of variable names; terms involving any of
  these variables are excluded.

- order:

  optional integer vector specifying term orders to keep (e.g., `1L` for
  main effects only, `2L` for interactions only).

- ...:

  additional filtering arguments passed to the internal term filter.

## Value

A character vector of matching term labels.

## Details

These methods return the term labels stored in `object`, making it easy
to pass subsets of term labels directly to
[`plot.mid()`](https://ryo-asashi.github.io/midr/reference/plot.mid.md),
[`subset.mid()`](https://ryo-asashi.github.io/midr/reference/subset.mid.md),
or
[`predict.mid()`](https://ryo-asashi.github.io/midr/reference/predict.mid.md).
Filtering arguments (`require`, `remove`, `order`) can be combined to
select specific main effects or interactions.

## See also

[`labels`](https://rdrr.io/r/base/labels.html),
[`interpret`](https://ryo-asashi.github.io/midr/reference/interpret.md),
[`labels.midlist`](https://ryo-asashi.github.io/midr/reference/labels.midlist.md),
[`subset.mid`](https://ryo-asashi.github.io/midr/reference/subset.mid.md)

## Examples

``` r
mid <- interpret(Ozone ~ (Wind + Temp + Solar.R)^2, data = airquality, lambda = 0.5)
#> 'model' not passed: response variable in 'data' is used
#> not strictly centered: max absolute average effect = 1.22731e-07

# Extract all term labels, or only main effects
labels(mid)
#> [1] "Wind"         "Temp"         "Solar.R"      "Wind:Temp"    "Wind:Solar.R"
#> [6] "Temp:Solar.R"
labels(mid, order = 1L)
#> [1] "Wind"    "Temp"    "Solar.R"

# Filter terms involving "Wind" and plot their importance
imp <- eval_importance(mid)
plot(imp, terms = labels(imp, require = "Wind"))
```
