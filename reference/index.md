# Package index

## Fit MID Models

Construct a global surrogate MID model and inspect or visualize its
components.

- [`interpret()`](https://ryo-asashi.github.io/midr/reference/interpret.md)
  : Fit MID Models

### Visualization

- [`plot(`*`<mid>`*`)`](https://ryo-asashi.github.io/midr/reference/plot.mid.md)
  [`ggmid()`](https://ryo-asashi.github.io/midr/reference/plot.mid.md) :
  Plot MID Component Functions
- [`plot(`*`<mids>`*`)`](https://ryo-asashi.github.io/midr/reference/plot.mids.md)
  [`ggmid(`*`<mids>`*`)`](https://ryo-asashi.github.io/midr/reference/plot.mids.md)
  : Compare MID Component Functions Across Models
- [`persp(`*`<mid>`*`)`](https://ryo-asashi.github.io/midr/reference/persp.mid.md)
  : Perspective Plots of MID Component Functions

### Prediction & Inspection

- [`predict(`*`<mid>`*`)`](https://ryo-asashi.github.io/midr/reference/predict.mid.md)
  [`predict(`*`<mids>`*`)`](https://ryo-asashi.github.io/midr/reference/predict.mid.md)
  : Predict Method for Fitted MID Models
- [`summary(`*`<mid>`*`)`](https://ryo-asashi.github.io/midr/reference/summary.mid.md)
  [`summary(`*`<mids>`*`)`](https://ryo-asashi.github.io/midr/reference/summary.mid.md)
  : Summarize MID Models
- [`subset(`*`<mid>`*`)`](https://ryo-asashi.github.io/midr/reference/subset.mid.md)
  [`subset(`*`<mids>`*`)`](https://ryo-asashi.github.io/midr/reference/subset.mid.md)
  [`coef(`*`<mid>`*`)`](https://ryo-asashi.github.io/midr/reference/subset.mid.md)
  [`coef(`*`<midrib>`*`)`](https://ryo-asashi.github.io/midr/reference/subset.mid.md)
  : Extract Submodels and Coefficients from MID Models
- [`labels(`*`<mid>`*`)`](https://ryo-asashi.github.io/midr/reference/labels.mid.md)
  [`labels(`*`<midimp>`*`)`](https://ryo-asashi.github.io/midr/reference/labels.mid.md)
  [`labels(`*`<midcon>`*`)`](https://ryo-asashi.github.io/midr/reference/labels.mid.md)
  [`labels(`*`<midbrk>`*`)`](https://ryo-asashi.github.io/midr/reference/labels.mid.md)
  [`labels(`*`<midsen>`*`)`](https://ryo-asashi.github.io/midr/reference/labels.mid.md)
  : Extract and Filter Term Labels
- [`print(`*`<mid>`*`)`](https://ryo-asashi.github.io/midr/reference/print.mid.md)
  [`print(`*`<mids>`*`)`](https://ryo-asashi.github.io/midr/reference/print.mid.md)
  : Print MID Models

## Post-hoc Explanations

Evaluate feature importance, local prediction breakdowns, conditional
expectations, and sensitivity indices.

### Term and Variable Importance

- [`eval_importance()`](https://ryo-asashi.github.io/midr/reference/eval_importance.md)
  : Evaluate Term and Variable Importance
- [`plot(`*`<midimp>`*`)`](https://ryo-asashi.github.io/midr/reference/plot.midimp.md)
  [`ggmid(`*`<midimp>`*`)`](https://ryo-asashi.github.io/midr/reference/plot.midimp.md)
  : Plot Term and Variable Importance
- [`plot(`*`<midimps>`*`)`](https://ryo-asashi.github.io/midr/reference/plot.midimps.md)
  [`ggmid(`*`<midimps>`*`)`](https://ryo-asashi.github.io/midr/reference/plot.midimps.md)
  : Compare Term and Variable Importance Across Models

### Prediction Breakdowns

- [`eval_breakdown()`](https://ryo-asashi.github.io/midr/reference/eval_breakdown.md)
  : Evaluate Prediction Breakdowns
- [`plot(`*`<midbrk>`*`)`](https://ryo-asashi.github.io/midr/reference/plot.midbrk.md)
  [`ggmid(`*`<midbrk>`*`)`](https://ryo-asashi.github.io/midr/reference/plot.midbrk.md)
  : Plot Prediction Breakdown
- [`plot(`*`<midbrks>`*`)`](https://ryo-asashi.github.io/midr/reference/plot.midbrks.md)
  [`ggmid(`*`<midbrks>`*`)`](https://ryo-asashi.github.io/midr/reference/plot.midbrks.md)
  : Compare Prediction Breakdowns Across Models

### Conditional Expectations

- [`eval_conditional()`](https://ryo-asashi.github.io/midr/reference/eval_conditional.md)
  : Evaluate Conditional Expectations
- [`plot(`*`<midcon>`*`)`](https://ryo-asashi.github.io/midr/reference/plot.midcon.md)
  [`ggmid(`*`<midcon>`*`)`](https://ryo-asashi.github.io/midr/reference/plot.midcon.md)
  : Plot Conditional Expectations
- [`plot(`*`<midcons>`*`)`](https://ryo-asashi.github.io/midr/reference/plot.midcons.md)
  [`ggmid(`*`<midcons>`*`)`](https://ryo-asashi.github.io/midr/reference/plot.midcons.md)
  : Compare Conditional Expectations Across Models

### Sensitivity Indices

- [`eval_sensitivity()`](https://ryo-asashi.github.io/midr/reference/eval_sensitivity.md)
  : Evaluate Sensitivity Indices
- [`plot(`*`<midsen>`*`)`](https://ryo-asashi.github.io/midr/reference/plot.midsen.md)
  [`ggmid(`*`<midsen>`*`)`](https://ryo-asashi.github.io/midr/reference/plot.midsen.md)
  : Plot Sensitivity Indices
- [`plot(`*`<midsens>`*`)`](https://ryo-asashi.github.io/midr/reference/plot.midsens.md)
  [`ggmid(`*`<midsens>`*`)`](https://ryo-asashi.github.io/midr/reference/plot.midsens.md)
  : Compare Sensitivity Indices Across Models

## Collections

Bundle and manage multiple MID models or evaluation results.

- [`midlist()`](https://ryo-asashi.github.io/midr/reference/midlist.md)
  [`as.midlist()`](https://ryo-asashi.github.io/midr/reference/midlist.md)
  : Combine MID Objects
- [`` `[`( ``*`<midlist>`*`)`](https://ryo-asashi.github.io/midr/reference/extract.midlist.md)
  [`` `[`( ``*`<midrib>`*`)`](https://ryo-asashi.github.io/midr/reference/extract.midlist.md)
  [`` `[[`( ``*`<midrib>`*`)`](https://ryo-asashi.github.io/midr/reference/extract.midlist.md)
  : Subset MID Collection Objects
- [`labels(`*`<midlist>`*`)`](https://ryo-asashi.github.io/midr/reference/labels.midlist.md)
  [`labels(`*`<midrib>`*`)`](https://ryo-asashi.github.io/midr/reference/labels.midlist.md)
  [`` `labels<-`() ``](https://ryo-asashi.github.io/midr/reference/labels.midlist.md)
  : Label MID Collection Objects

## Themes & Options

Customize monograph visual styles and package-wide defaults.

- [`theme_monograph()`](https://ryo-asashi.github.io/midr/reference/theme_monograph.md)
  : Monograph Visual Theme for ggplot2
- [`par_monograph()`](https://ryo-asashi.github.io/midr/reference/par_monograph.md)
  : Monograph Graphical Parameters for Base Graphics
- [`midr_options()`](https://ryo-asashi.github.io/midr/reference/midr_options.md)
  : Set or Get Global Options for midr

## Extending & Utilities

Low-level helpers for custom prediction wrappers, links, and encoders.

- [`get_yhat()`](https://ryo-asashi.github.io/midr/reference/get_yhat.md)
  : Wrapper Prediction Function
- [`make_link()`](https://ryo-asashi.github.io/midr/reference/make_link.md)
  : Extended Parametric Link Functions
- [`make_encoder()`](https://ryo-asashi.github.io/midr/reference/make_encoder.md)
  [`encode()`](https://ryo-asashi.github.io/midr/reference/make_encoder.md)
  : Create Variable Encoders and Encode Data
