# tests/testthat/test-eval.R

test_that("eval_importance() works for mid and mids with term and variable aggregation", {
  aq <- stats::na.omit(airquality)
  mid <- interpret(Ozone ~ (Wind + Temp)^2, data = aq, lambda = 0.5, verbosity = 0L)

  imp_t <- eval_importance(mid, data = aq)
  expect_s3_class(imp_t, "midimp")
  expect_true(all(c("term", "importance", "order") %in% names(summary(imp_t))))
  expect_equal(nrow(as.data.frame(imp_t, long = TRUE)), nrow(aq) * nrow(summary(imp_t)))

  imp_v <- eval_importance(mid, data = aq, by = "variable", measure = "rmse")
  expect_equal(sort(as.character(summary(imp_v)$term)), c("Temp", "Wind"))
  expect_false("order" %in% names(summary(imp_v)))

  mids <- interpret(cbind(Sepal.Length, Sepal.Width) ~ Petal.Length + Species, data = iris, verbosity = 0L)
  imps <- eval_importance(mids, by = "variable")
  expect_s3_class(imps, "midimps")
  expect_equal(colnames(summary(imps)), c("term", "Sepal.Length", "Sepal.Width"))
})

test_that("eval_breakdown() works for single and multiple rows", {
  mid <- interpret(mpg ~ (wt + hp)^2, data = mtcars, lambda = 0.5, verbosity = 0L)

  brk1 <- eval_breakdown(mid, data = mtcars, rows = "Mazda RX4")
  expect_s3_class(brk1, "midbrk")
  expect_true(all(c("term", "effect", "order") %in% names(brk1$breakdown)))
  expect_equal(brk1$intercept + sum(brk1$breakdown$effect), brk1$prediction, tolerance = 1e-10)

  brks <- eval_breakdown(mid, data = mtcars, rows = c("Mazda RX4", "Toyota Corolla"), by = "variable")
  expect_s3_class(brks, "midbrks")
  expect_equal(colnames(summary(brks)), c("term", "Mazda RX4", "Toyota Corolla"))
  expect_equal(colnames(as.data.frame(brks)), c("term", "label", "effect"))
})

test_that("eval_conditional() evaluates ICE and preserves non-syntactic column names", {
  aq <- stats::na.omit(airquality)
  mid <- interpret(Ozone ~ log(Wind) + Temp, data = aq, lambda = 0.5, verbosity = 0L)

  con <- eval_conditional(mid, variable = "log(Wind)", data = aq, max.nsamples = 10L)
  expect_s3_class(con, "midcon")
  expect_true("log(Wind)" %in% names(con$observed))
  expect_true("log(Wind)" %in% names(con$conditional))
})

test_that("eval_sensitivity() decomposes variance for mid and mids with weights", {
  mid <- interpret(
    Sepal.Length ~ (Petal.Length + Petal.Width + Species)^2,
    data = iris, lambda = 0.5, verbosity = 0L
  )

  sen_t <- eval_sensitivity(mid)
  expect_s3_class(sen_t, "midsen")
  smry_t <- summary(sen_t)
  expect_true(all(c("term", "structural", "correlative", "hierarchical", "total", "order") %in% names(smry_t)))
  expect_equal(smry_t$structural + smry_t$correlative + smry_t$hierarchical, smry_t$total, tolerance = 1e-12)
  expect_equal(sum(smry_t$total), 1, tolerance = 1e-7)
  expect_true(is.matrix(sen_t$covariance))
  expect_equal(sum(sen_t$covariance), attr(sen_t, "variance"), tolerance = 1e-10)
  expect_equal(sort(labels(sen_t, order = 1L)), c("Petal.Length", "Petal.Width", "Species"))

  sen_v <- eval_sensitivity(mid, by = "variable")
  smry_v <- summary(sen_v)
  expect_false(any(c("hierarchical", "order") %in% names(smry_v)))
  expect_equal(sum(smry_v$total), 1, tolerance = 1e-7)

  w <- seq_len(nrow(iris))
  sen_w <- eval_sensitivity(mid, weights = w)
  expect_equal(sum(sen_w$sensitivity$total), 1, tolerance = 1e-7)
  expect_false(isTRUE(all.equal(sen_w$sensitivity$total, sen_t$sensitivity$total)))

  mids <- interpret(cbind(Sepal.Length, Sepal.Width) ~ Petal.Length + Species, data = iris, verbosity = 0L)
  sens <- eval_sensitivity(mids, by = "variable")
  expect_s3_class(sens, "midsens")
  expect_equal(colnames(summary(sens)), c("term", "Sepal.Length", "Sepal.Width"))
  expect_equal(colnames(as.data.frame(sens)), c("term", "label", "total"))
})

test_that("plot(), persp(), and ggmid() run without error across classes", {
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)

  mid <- interpret(Volume ~ Girth * Height, data = trees, lambda = 0.2, verbosity = 0L)
  imp <- eval_importance(mid)
  brk <- eval_breakdown(mid, data = trees, rows = 1L)
  con <- eval_conditional(mid, variable = "Girth", data = trees, max.nsamples = 10L)
  sen <- eval_sensitivity(mid)
  sens <- midlist(a = sen, b = eval_sensitivity(mid, weights = seq_len(nrow(trees))))

  expect_no_error(plot(mid, terms = c("Girth", "Girth:Height")))
  expect_no_error(persp(mid, terms = "Girth:Height"))
  expect_no_error(plot(imp))
  expect_no_error(plot(imp, type = "heatmap"))
  expect_no_error(plot(brk))
  expect_no_error(plot(con, var.color = Height))
  expect_no_error(plot(sen))
  expect_no_error(plot(sen, type = "dotchart"))
  expect_no_error(plot(sen, type = "waterfall"))
  expect_no_error(plot(sen, type = "heatmap"))
  expect_no_error(plot(sens, type = "series", value = "correlative"))

  if (requireNamespace("ggplot2", quietly = TRUE)) {
    expect_s3_class(ggmid(mid, terms = "Girth"), "ggplot")
    expect_s3_class(ggmid(imp, type = "heatmap"), "ggplot")
    expect_s3_class(ggmid(brk), "ggplot")
    expect_s3_class(ggmid(con, var.color = Height), "ggplot")
    expect_s3_class(ggmid(sen, type = "barplot"), "ggplot")
    expect_s3_class(ggmid(sen, type = "waterfall"), "ggplot")
    expect_s3_class(ggmid(sen, type = "heatmap"), "ggplot")
    expect_s3_class(ggmid(sens, type = "series", value = "structural"), "ggplot")
  }
})
