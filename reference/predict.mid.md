# Predict Method for Fitted MID Models

[`predict()`](https://rdrr.io/r/stats/predict.html) methods for
obtaining predictions from a fitted MID model ("mid") or a collection of
MID models ("mids"). It can be used to predict on new data or to
retrieve the fitted values from the original data.

## Usage

``` r
# S3 method for class 'mid'
predict(
  object,
  newdata = NULL,
  type = c("response", "link", "terms"),
  terms = NULL,
  na.action = stats::na.pass,
  ...
)

# S3 method for class 'mids'
predict(
  object,
  newdata = NULL,
  type = c("response", "link", "terms"),
  terms = NULL,
  na.action = stats::na.pass,
  ...
)
```

## Arguments

- object:

  a fitted model object of class "mid", or a collection object ("mids")
  to be used for prediction.

- newdata:

  a data frame of the new observations. If not provided, data is
  extracted based on the function call.

- type:

  the type of prediction required. One of "response", "link", or
  "terms".

- terms:

  a character vector of term labels or an object coercible to a
  [`terms.object`](https://rdrr.io/r/stats/terms.object.html),
  specifying a subset of component functions to use for predictions.

- na.action:

  a function or character string specifying what should happen when the
  data contain `NA` values.

- ...:

  further arguments passed to or from other methods.

## Value

For a single "mid" object, `predict.mid()` returns a numeric vector if
`type` is "response" or "link", or a numeric matrix if `type = "terms"`.

For a collection ("mids"), `predict.mids()` returns a numeric matrix
where each column corresponds to a model if `type` is "response" or
"link", or a list of numeric matrices if `type = "terms"`.

## Details

The `type` argument allows you to specify the scale of the prediction.
By default (`type = "response"`), the function returns predictions on
the original scale of the response variable. Alternatively, you can
obtain predictions on the scale of the linear predictor by setting
`type = "link"`. For a detailed breakdown, setting `type = "terms"`
returns a matrix where each column represents the contribution of a
specific model term on the linear predictor scale.

The `terms` argument allows for predictions based on a subset of the
model's component functions, excluding others.

## See also

[`predict`](https://rdrr.io/r/stats/predict.html),
[`interpret`](https://ryo-asashi.github.io/midr/reference/interpret.md),
[`get_yhat`](https://ryo-asashi.github.io/midr/reference/get_yhat.md)

## Examples

``` r
data(airquality, package = "datasets")
test <- 1:10
mid <- interpret(Ozone ~ .^2, airquality[-test, ], lambda = 1, link = "log")
#> 'model' not passed: response variable in 'data' is used

# Predict on new data
predict(mid, airquality[test, ])
#>  [1] 21.035533 13.351113 15.548689 11.694614  7.048164 12.733923 14.162021
#>  [8]  9.208335  6.916629 18.307840

# Get predictions on the link scale
predict(mid, airquality[test, ], type = "link")
#>  [1] 3.046213 2.591600 2.743976 2.459128 1.952767 2.544270 2.650564 2.220109
#>  [9] 1.933928 2.907329

# Get the contributions of specific terms
predict(mid, airquality[test, ], terms = c("Temp", "Wind"), type = "terms")
#>             Temp        Wind
#>  [1,] -0.4433306  0.03670990
#>  [2,] -0.4705713 -0.07541408
#>  [3,] -0.4504898 -0.08357648
#>  [4,] -0.7367328 -0.10879559
#>  [5,] -1.0393930 -0.29706703
#>  [6,] -0.4898967 -0.24784741
#>  [7,] -0.5364629 -0.11382556
#>  [8,] -0.9264889 -0.15978588
#>  [9,] -0.8135847 -0.08026205
#> [10,] -0.4330160 -0.11382556
#> attr(,"constant")
#> [1] 3.44554
```
