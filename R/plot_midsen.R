# R/plot_midsen.R

#' Plot Sensitivity Indices
#'
#' @description
#' Visualize variance-based sensitivity indices for a \code{"midsen"} object.
#' \code{plot()} renders via base graphics, while \code{ggmid()} returns
#' \strong{ggplot2} objects via the \code{dualplot} engine.
#'
#' @param x,object a \code{"midsen"} object.
#' @param type visualization style: \code{"barplot"} (default) or
#'   \code{"dotchart"} for dodged \code{structural} and \code{correlative}
#'   indices, \code{"waterfall"} for cumulative \code{total} sensitivity, or
#'   \code{"heatmap"} for the term correlation matrix.
#' @param theme a color theme name or an object coercible to \code{"colortheme"}.
#'   For details, see \code{colortheme::colortheme()}.
#' @param terms optional character vector specifying which terms/variables to display.
#' @param max.nterms maximum number of terms to display (ignored for \code{"heatmap"};
#'   for \code{"waterfall"}, remaining terms are aggregated into \code{others}).
#' @param vline logical. If \code{TRUE} (default), draws a reference line at zero.
#' @param others character label for the aggregated residual category in
#'   \code{"waterfall"} plots (default \code{"others"}).
#' @param ... additional graphical parameters passed to \code{dualplot}.
#'
#' @examples
#' data(iris, package = "datasets")
#' mid <- interpret(Sepal.Length ~ (Petal.Length + Petal.Width + Species)^2, data = iris, lambda = 1)
#' sen <- eval_sensitivity(mid)
#'
#' plot(sen, type = "barplot", legend = "bottomright")
#' plot(sen, type = "waterfall", legend = "bottomleft")
#' plot(sen, type = "heatmap")
#'
#' if (requireNamespace("ggplot2", quietly = TRUE)) {
#'   ggmid(sen, type = "dotchart")
#' }
#' @returns
#' \code{plot()} returns \code{NULL} invisibly.
#' \code{ggmid()} returns a \code{"ggplot"} object.
#'
#' @seealso \code{\link{eval_sensitivity}}, \code{\link{plot.midsens}}
#'
#' @name plot.midsen
#' @rdname plot.midsen
#' @exportS3Method base::plot
#'
plot.midsen <- function(
    x, type = c("barplot", "dotchart", "waterfall", "heatmap"),
    theme = NULL, terms = NULL, max.nterms = 30L,
    vline = TRUE, others = "others", ...
) {
  render_midsen(
    x = x, type = type, theme = theme, terms = terms,
    max.nterms = max.nterms, vline = vline, others = others,
    engine = "graphics", ...
  )
  invisible(NULL)
}


#' @rdname plot.midsen
#' @exportS3Method midr::ggmid
#'
ggmid.midsen <- function(
    object, type = c("barplot", "dotchart", "waterfall", "heatmap"),
    theme = NULL, terms = NULL, max.nterms = 30L,
    vline = TRUE, others = "others", ...
) {
  render_midsen(
    x = object, type = type, theme = theme, terms = terms,
    max.nterms = max.nterms, vline = vline, others = others,
    engine = "ggplot2", ...
  )
}


#' @exportS3Method ggplot2::autoplot
#'
autoplot.midsen <- function(object, ...) {
  ggmid(object, ...)
}


#' Compare Sensitivity Indices Across Models
#'
#' @description
#' Compare sensitivity indices across a \code{"midsens"} collection.
#' \code{plot()} renders via base graphics, while \code{ggmid()} returns
#' \strong{ggplot2} objects via the \code{dualplot} engine.
#'
#' @param x,object a \code{"midsens"} collection object.
#' @param type visualization style: \code{"barplot"} (default), \code{"dotchart"},
#'   or \code{"series"}.
#' @param value character specifying which sensitivity index to compare:
#'   \code{"total"} (default), \code{"structural"}, \code{"correlative"}, or
#'   \code{"hierarchical"} (when \code{by = "term"}).
#' @param theme a color theme name or an object coercible to \code{"colortheme"}.
#'   For details, see \code{colortheme::colortheme()}.
#' @param terms optional character vector specifying which terms/variables to display.
#' @param max.nterms maximum number of terms to display.
#' @param vline logical. If \code{TRUE} (default), draws a reference line at zero
#'   for \code{"barplot"} and \code{"dotchart"}.
#' @param labels optional numeric or character vector of model labels.
#' @param ... additional graphical parameters passed to \code{dualplot}.
#'
#' @examples
#' data(iris, package = "datasets")
#' mids <- interpret(cbind(Sepal.Length, Sepal.Width) ~ .^2, data = iris, lambda = 1)
#' sens <- eval_sensitivity(mids, by = "variable")
#'
#' plot(sens, type = "dotchart", legend = "bottomright")
#' plot(sens, type = "series", value = "correlative", legend = "bottomleft")
#'
#' if (requireNamespace("ggplot2", quietly = TRUE)) {
#'   ggmid(sens, type = "barplot")
#' }
#' @returns
#' \code{plot()} returns \code{NULL} invisibly.
#' \code{ggmid()} returns a \code{"ggplot"} object.
#'
#' @seealso \code{\link{eval_sensitivity}}, \code{\link{midlist}}, \code{\link{plot.midsen}}
#'
#' @name plot.midsens
#' @rdname plot.midsens
#' @exportS3Method base::plot
#'
plot.midsens <- function(
    x, type = c("barplot", "dotchart", "series"),
    value = c("total", "structural", "correlative", "hierarchical"),
    theme = NULL, terms = NULL, max.nterms = 30L,
    vline = TRUE, labels = NULL, ...
) {
  render_midsens(
    x = x, type = type, value = value, theme = theme, terms = terms,
    max.nterms = max.nterms, vline = vline, labels = labels,
    engine = "graphics", ...
  )
  invisible(NULL)
}


#' @rdname plot.midsens
#' @exportS3Method midr::ggmid
#'
ggmid.midsens <- function(
    object, type = c("barplot", "dotchart", "series"),
    value = c("total", "structural", "correlative", "hierarchical"),
    theme = NULL, terms = NULL, max.nterms = 30L,
    vline = TRUE, labels = NULL, ...
) {
  render_midsens(
    x = object, type = type, value = value, theme = theme, terms = terms,
    max.nterms = max.nterms, vline = vline, labels = labels,
    engine = "ggplot2", ...
  )
}


#' @exportS3Method ggplot2::autoplot
#'
autoplot.midsens <- function(object, ...) {
  ggmid(object, ...)
}


# internal rendering engines ----

render_midsen <- function(
    x, type, theme, terms, max.nterms, vline, others, engine, ...
) {
  dots <- list(...)
  type <- match.arg(type, c("barplot", "dotchart", "waterfall", "heatmap"))
  sen <- x$sensitivity
  sen$term <- as.character(sen$term)

  if (type == "heatmap") {
    cov_mat <- x$covariance
    tags <- colnames(cov_mat)
    if (!is.null(terms)) {
      tags <- match_labels(terms, tags, nomatch = "omit")
      if (length(tags) == 0L) {
        stop("none of the specified 'terms' are in 'x'", call. = FALSE)
      }
      cov_mat <- cov_mat[tags, tags, drop = FALSE]
    }
    cor_mat <- cov_to_cor(cov_mat)
    use_theme <- theme %||% colortheme_default("diverging")
    return(call_dualplot(
      draw_matrix,
      list(
        z = cor_mat, zlim = c(-1, 1), middle = 0,
        xticks = tags, yticks = tags, theme = use_theme,
        legend.title = "correlation", engine = engine
      ),
      dots
    ))
  }

  if (type == "waterfall") {
    if (!is.null(terms)) {
      terms <- match_labels(terms, sen$term, nomatch = "omit")
      idx <- match(terms, sen$term)
      idx <- idx[!is.na(idx)]
      if (length(idx) == 0L) {
        stop("none of the specified 'terms' are in 'x'", call. = FALSE)
      }
      resid_idx <- setdiff(seq_len(nrow(sen)), idx)
      sen <- sen[idx, , drop = FALSE]
      if (length(resid_idx) > 0L) {
        extra <- sen[1L, , drop = FALSE]
        extra$term <- others
        extra$total <- sum(x$sensitivity$total[resid_idx])
        if ("order" %in% names(extra)) extra$order <- NA
        sen <- rbind(sen, extra)
      }
    }
    nmax <- min(max.nterms, nrow(sen), na.rm = TRUE)
    if (!is.na(nmax) && nmax < nrow(sen)) {
      resid_sum <- sum(sen$total[seq.int(nmax, nrow(sen))])
      sen <- sen[seq_len(nmax - 1L), , drop = FALSE]
      extra <- sen[1L, , drop = FALSE]
      extra$term <- others
      extra$total <- resid_sum
      if ("order" %in% names(extra)) extra$order <- NA
      sen <- rbind(sen, extra)
    }

    use_theme <- theme %||% colortheme_default("qualitative")
    ct <- colortheme::colortheme(use_theme)
    if (ct$type == "qualitative") {
      tvals <- factor(
        ifelse(sen$total > 0, "positive", "negative"),
        levels = c("negative", "positive")
      )
      ltitle <- "sign"
    } else {
      tvals <- sen$total
      ltitle <- "total"
    }
    cs <- cumsum(c(0, sen$total))
    from_vals <- cs[seq_len(nrow(sen))]
    to_vals <- cs[seq_len(nrow(sen)) + 1L]
    return(call_dualplot(
      draw_bars,
      list(
        to = to_vals, from = from_vals, ticks = sen$term, horizontal = TRUE,
        type = "bar", connect = TRUE,
        vline = if (isTRUE(vline)) 0 else NULL,
        theme = use_theme, theme.values = tvals,
        legend.title = ltitle, xlab = "cumulative sensitivity", engine = engine
      ),
      dots
    ))
  }

  # barplot / dotchart (dodged structural and correlative)
  if (!is.null(terms)) {
    terms <- match_labels(terms, sen$term, nomatch = "omit")
    idx <- match(terms, sen$term, nomatch = 0L)
    sen <- sen[idx, , drop = FALSE]
  }
  if (nrow(sen) == 0L) {
    stop("none of the specified 'terms' are in 'x'", call. = FALSE)
  }
  if (!is.null(max.nterms) && !is.na(max.nterms)) {
    sen <- utils::head(sen, max.nterms)
  }

  comp_cols <- c("structural", "correlative")
  mat <- as.matrix(sen[, comp_cols, drop = FALSE])
  n <- nrow(mat)
  use_theme <- theme %||% colortheme_default("qualitative")
  tvals <- rep(factor(comp_cols, levels = comp_cols), each = n)
  bar_type <- if (type == "dotchart") "dot" else "bar"

  call_dualplot(
    draw_bars,
    list(
      to = mat, ticks = sen$term, horizontal = TRUE, type = bar_type,
      vline = if (isTRUE(vline)) 0 else NULL,
      theme = use_theme, theme.values = tvals,
      legend.title = NULL, xlab = "sensitivity", engine = engine
    ),
    dots
  )
}


render_midsens <- function(
    x, type, value, theme, terms, max.nterms, vline, labels, engine, ...
) {
  dots <- list(...)
  type <- match.arg(type, c("barplot", "dotchart", "series"))
  value <- match.arg(value, c("total", "structural", "correlative", "hierarchical"))
  if (value == "hierarchical" && !"hierarchical" %in% names(x[[1L]]$sensitivity)) {
    stop("value = 'hierarchical' is only supported when 'by = \"term\"'", call. = FALSE)
  }

  sen <- summarize_midlist(
    object = x, shape = "long",
    dfname = "sensitivity", keycol = "term", valcol = value, keys = "term"
  )
  olabs <- as.character(unique(sen$label))
  labels <- labels %||% olabs
  if (length(labels) != length(olabs)) {
    stop("length of 'labels' must match the number of models in 'x'", call. = FALSE)
  }
  sen$label <- labels[match(as.character(sen$label), olabs)]
  nums <- suppressWarnings(as.numeric(labels))
  labels_parsed <- if (!anyNA(nums)) nums else factor(labels, levels = unique(labels))
  discrete_labels <- is_discrete(labels_parsed)

  all_terms <- as.character(unique(sen$term))
  terms <- if (is.null(terms)) {
    all_terms
  } else {
    match_labels(terms, all_terms, nomatch = "omit")
  }
  if (!is.null(max.nterms) && !is.na(max.nterms)) {
    terms <- utils::head(terms, max.nterms)
  }
  if (length(terms) == 0L) {
    stop("none of the specified 'terms' are in 'x'", call. = FALSE)
  }

  n <- length(terms)
  m <- length(labels)
  mat <- matrix(NA_real_, nrow = n, ncol = m, dimnames = list(terms, as.character(labels)))
  for (j in seq_len(m)) {
    subsen <- sen[as.character(sen$label) == as.character(labels[j]), , drop = FALSE]
    mat[, j] <- subsen[[value]][match(terms, as.character(subsen$term))]
  }

  if (type %in% c("barplot", "dotchart")) {
    th <- theme %||% colortheme_default(if (discrete_labels) "qualitative" else "sequential")
    bar_type <- if (type == "dotchart") "dot" else "bar"
    return(call_dualplot(
      draw_bars,
      list(
        to = mat, ticks = terms, horizontal = TRUE, type = bar_type,
        vline = if (isTRUE(vline)) 0 else NULL,
        theme = th, theme.values = rep(labels_parsed, each = n),
        legend.title = NULL, xlab = value, engine = engine
      ),
      dots
    ))
  }

  # series
  th <- theme %||% colortheme_default("qualitative")
  ymat <- t(mat)
  colnames(ymat) <- terms
  call_dualplot(
    draw_lines,
    list(
      x = labels_parsed, y = ymat, discrete = discrete_labels,
      theme = th, theme.values = factor(terms, levels = terms),
      legend.title = NULL, xlab = "", ylab = value, engine = engine
    ),
    dots
  )
}


cov_to_cor <- function(cov_mat) {
  d <- diag(cov_mat)
  if (any(d <= 0, na.rm = TRUE)) {
    cor_mat <- matrix(0, nrow = nrow(cov_mat), ncol = ncol(cov_mat), dimnames = dimnames(cov_mat))
    pos <- d > 0
    if (any(pos)) {
      cor_mat[pos, pos] <- stats::cov2cor(cov_mat[pos, pos, drop = FALSE])
    }
    diag(cor_mat) <- ifelse(d > 0, 1, 0)
    return(cor_mat)
  }
  stats::cov2cor(cov_mat)
}
