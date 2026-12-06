# Evaluate Sensitivity Indices

`eval_sensitivity()` evaluates variance-based global sensitivity indices
of a fitted MID model using Hierarchically Orthogonal Functional
Decomposition (HOFD). It decomposes the total output variance of the
model into structural (`structural`), correlative (`correlative`), and
hierarchical non-orthogonality (`hierarchical`) contributions.

## Usage

``` r
eval_sensitivity(object, ...)

# S3 method for class 'mid'
eval_sensitivity(
  object,
  data = NULL,
  weights = NULL,
  sort = TRUE,
  by = c("term", "variable"),
  nil = 1e-09,
  ...
)

# S3 method for class 'mids'
eval_sensitivity(
  object,
  data = NULL,
  weights = NULL,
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

  a data.frame containing observations for computing sensitivity
  indices. Extracted automatically from `object` when omitted.

- weights:

  an optional numeric vector of sample weights.

- sort:

  logical. If `TRUE` (default), sorts output in descending order of
  `total` sensitivity.

- by:

  character: `"term"` (default) for component-term sensitivity or
  `"variable"` for variable-level sensitivity (splitting interactions
  equally among constituent variables).

- nil:

  a threshold for the intercept and coefficients to be treated as zero.
  The default is `1e-9`.

## Value

For a `"mid"` object, an object of class `"midsen"` containing
`sensitivity`, `covariance`, and `by`. For a `"mids"` collection, a
collection of class `c("midsens", "midlist")`.

## Details

For component evaluations \\g_J(\mathbf{x}\_J)\\ obtained via
`predict(object, data, type = "terms")`, the covariance matrix
\\\Sigma\\ yields the variance decomposition:

\$\$S_J^{\text{structural}} = \mathrm{Var}(g_J) / \mathrm{Var}(g),\$\$
\$\$S_J^{\text{correlative}} = \sum\_{J' \in \mathcal{U}\_J}
\mathrm{Cov}(g_J, g\_{J'}) / \mathrm{Var}(g),\$\$
\$\$S_J^{\text{hierarchical}} = \sum\_{J' \in \mathcal{C}\_J \setminus
\\J\\} \mathrm{Cov}(g_J, g\_{J'}) / \mathrm{Var}(g),\$\$

where \\\mathcal{C}\_J\\ is the set of comparable terms (\\J' \subset
J\\ or \\J \subset J'\\) and \\\mathcal{U}\_J\\ is the set of
incomparable terms. Their sum `total` satisfies \\\sum_J
S_J^{\text{total}} = 1\\. Under exact hierarchical orthogonality,
`hierarchical` equals zero; non-zero values quantify numerical leakage
caused by differing knot counts `k`, smoothing `lambda`, or
out-of-sample evaluation.

## See also

[`interpret`](https://ryo-asashi.github.io/midr/reference/interpret.md),
[`plot.midsen`](https://ryo-asashi.github.io/midr/reference/plot.midsen.md),
[`plot.midsens`](https://ryo-asashi.github.io/midr/reference/plot.midsens.md)

## Examples

``` r
data(airquality, package = "datasets")
aq <- na.omit(airquality)
mid <- interpret(Ozone ~ (Solar.R + Wind + Temp)^2, data = aq, lambda = 0.5)
#> 'model' not passed: response variable in 'data' is used
#> not strictly centered: max absolute average effect = 1.22731e-07

eval_sensitivity(mid)
#> 
#> Sensitivity Indices by Term (111 Observations)
#> 
#> Total Variance: 859.92
#> 
#> Sensitivity:
#>           term structural correlative hierarchical     total order
#> 1         Temp 0.28002677   0.1723770   0.00036171 0.4527655     1
#> 2         Wind 0.26407778   0.1538541   0.00097351 0.4189054     1
#> 3      Solar.R 0.05978075   0.0586488   0.00041093 0.1188405     1
#> 4 Solar.R:Wind 0.00129067   0.0027764   0.00081096 0.0048780     2
#> 5    Wind:Temp 0.00065543   0.0010736   0.00059747 0.0023265     2
#> 6 Solar.R:Temp 0.00063147   0.0013150   0.00033771 0.0022842     2
eval_sensitivity(mid, by = "variable")
#> 
#> Sensitivity Indices by Variable (111 Observations)
#> 
#> Total Variance: 859.92
#> 
#> Sensitivity:
#>      term structural correlative   total
#> 1    Temp   0.280732    0.174339 0.45507
#> 2    Wind   0.265632    0.156875 0.42251
#> 3 Solar.R   0.060834    0.061587 0.12242
```
