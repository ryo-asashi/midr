# R/eval_sensitivity.R

#' Evaluate Sensitivity Indices
#'
#' @description
#' \code{eval_sensitivity()} evaluates variance-based global sensitivity indices
#' of a fitted MID model using Hierarchically Orthogonal Functional Decomposition
#' (HOFD). It decomposes the total output variance of the model into structural
#' (\code{structural}), correlative (\code{correlative}), and hierarchical
#' non-orthogonality (\code{hierarchical}) contributions.
#'
#' @details
#' For component evaluations \eqn{g_J(\mathbf{x}_J)} obtained via
#' \code{predict(object, data, type = "terms")}, the covariance matrix
#' \eqn{\Sigma} yields the variance decomposition:
#'
#' \deqn{S_J^{\text{structural}} = \mathrm{Var}(g_J) / \mathrm{Var}(g),}
#' \deqn{S_J^{\text{correlative}} = \sum_{J' \in \mathcal{U}_J} \mathrm{Cov}(g_J, g_{J'}) / \mathrm{Var}(g),}
#' \deqn{S_J^{\text{hierarchical}} = \sum_{J' \in \mathcal{C}_J \setminus \{J\}} \mathrm{Cov}(g_J, g_{J'}) / \mathrm{Var}(g),}
#'
#' where \eqn{\mathcal{C}_J} is the set of comparable terms (\eqn{J' \subset J} or
#' \eqn{J \subset J'}) and \eqn{\mathcal{U}_J} is the set of incomparable terms.
#' Their sum \code{total} satisfies \eqn{\sum_J S_J^{\text{total}} = 1}.
#' Under exact hierarchical orthogonality, \code{hierarchical} equals zero;
#' non-zero values quantify numerical leakage caused by differing knot counts
#' \code{k}, smoothing \code{lambda}, or out-of-sample evaluation.
#'
#' @param object a \code{"mid"} or \code{"mids"} object.
#' @param ... additional arguments passed to methods.
#'
#' @examples
#' data(airquality, package = "datasets")
#' aq <- na.omit(airquality)
#' mid <- interpret(Ozone ~ (Solar.R + Wind + Temp)^2, data = aq, lambda = 0.5)
#'
#' eval_sensitivity(mid)
#' eval_sensitivity(mid, by = "variable")
#' @returns
#' For a \code{"mid"} object, an object of class \code{"midsen"} containing
#' \code{sensitivity}, \code{covariance}, and \code{by}.
#' For a \code{"mids"} collection, a collection of class \code{c("midsens", "midlist")}.
#'
#' @seealso \code{\link{interpret}}, \code{\link{plot.midsen}}, \code{\link{plot.midsens}}
#'
#' @export eval_sensitivity
#'
eval_sensitivity <- function(object, ...)
UseMethod("eval_sensitivity")


#' @rdname eval_sensitivity
#' @param data a data.frame containing observations for computing sensitivity
#'   indices. Extracted automatically from \code{object} when omitted.
#' @param weights an optional numeric vector of sample weights.
#' @param sort logical. If \code{TRUE} (default), sorts output in descending
#'   order of \code{total} sensitivity.
#' @param by character: \code{"term"} (default) for component-term sensitivity
#'   or \code{"variable"} for variable-level sensitivity (splitting interactions
#'   equally among constituent variables).
#' @param nil a threshold for the intercept and coefficients to be treated as zero. The default is \code{1e-9}.
#' @exportS3Method midr::eval_sensitivity
#'
eval_sensitivity.mid <- function(
    object, data = NULL, weights = NULL, sort = TRUE,
    by = c("term", "variable"), nil = 1e-9, ...
) {
  by <- match.arg(by)

  if (is.null(data)) {
    data <- model_data(object, env = parent.frame())
    if (is.null(data)) {
      stop("'data' must be supplied when model data cannot be recovered", call. = FALSE)
    }
    if (is.null(weights)) {
      weights <- stats::model.weights(data) %||% object$weights
    }
  } else if (is.null(weights)) {
    weights <- stats::model.weights(data)
  }

  preds <- stats::predict(object, newdata = data, type = "terms", na.action = stats::na.pass)
  if (!is.null(weights)) {
    if (length(weights) != nrow(preds)) {
      stop("length of 'weights' must match the number of rows in 'data'", call. = FALSE)
    }
    if (diff(range(weights, na.rm = TRUE)) == 0) {
      weights <- NULL
    }
  }

  if (by == "variable") {
    preds <- aggregate_effects_by_variable(preds)
  }

  if (!is.null(weights)) {
    ok <- stats::complete.cases(preds) & !is.na(weights)
    n <- sum(ok)
    cov_mat <- stats::cov.wt(preds[ok, , drop = FALSE], wt = weights[ok], method = "ML")$cov
  } else {
    ok <- stats::complete.cases(preds)
    n <- sum(ok)
    cov_mat <- stats::cov(preds[ok, , drop = FALSE])
  }

  v_total <- sum(cov_mat)
  if (v_total <= 0) {
    stop("total variance is non-positive; cannot compute sensitivity indices", call. = FALSE)
  }

  m <- ncol(cov_mat)
  nm <- colnames(cov_mat)
  s_v <- diag(cov_mat) / v_total
  s_c <- numeric(m)
  s_h <- numeric(m)

  if (by == "term" && m > 1L) {
    term_vars <- lapply(nm, get_variables)
    for (i in seq_len(m)) {
      vi <- term_vars[[i]]
      comp <- vapply(
        seq_len(m),
        function(j) j != i && (all(vi %in% term_vars[[j]]) || all(term_vars[[j]] %in% vi)),
        logical(1L)
      )
      uncomp <- (seq_len(m) != i) & !comp
      s_h[i] <- sum(cov_mat[i, comp]) / v_total
      s_c[i] <- sum(cov_mat[i, uncomp]) / v_total
    }
  } else if (m > 1L) {
    for (i in seq_len(m)) {
      s_c[i] <- sum(cov_mat[i, seq_len(m) != i]) / v_total
    }
  }

  if (nil > 0) {
    s_v[abs(s_v) <= nil] <- 0
    s_c[abs(s_c) <= nil] <- 0
    s_h[abs(s_h) <= nil] <- 0
  }
  s_tot <- s_v + s_c + s_h
  names(s_tot) <- nm

  ord <- if (isTRUE(sort)) order(s_tot, decreasing = TRUE) else seq_len(m)
  nm_ord <- nm[ord]
  cov_mat <- cov_mat[ord, ord, drop = FALSE]

  df <- data.frame(
    term        = factor(nm_ord, levels = rev(nm_ord)),
    structural  = unname(s_v[ord]),
    correlative = unname(s_c[ord]),
    stringsAsFactors = FALSE
  )
  if (by == "term") {
    df$hierarchical <- unname(s_h[ord])
  }
  df$total <- unname(s_tot[ord])

  if (by == "term") {
    df$order <- as.factor(vapply(
      nm_ord,
      function(t) length(get_variables(t)),
      integer(1L)
    ))
  }

  out <- list(
    sensitivity = df,
    covariance  = cov_mat,
    by          = by
  )
  attr(out, "n") <- n
  attr(out, "variance") <- v_total
  attr(out, "term.labels") <- nm_ord
  class(out) <- "midsen"
  out
}


#' @rdname eval_sensitivity
#' @exportS3Method midr::eval_sensitivity
#'
eval_sensitivity.mids <- function(
    object, data = NULL, weights = NULL,
    sort = TRUE, by = c("term", "variable"), ...
) {
  by <- match.arg(by)
  mods <- as.list(object)
  out <- suppressMessages(lapply(
    X = mods, FUN = eval_sensitivity.mid, data = data, weights = weights,
    sort = sort, by = by, ...
  ))
  class(out) <- c("midsens", "midlist")
  out
}


#' @exportS3Method base::print
#'
print.midsen <- function(x, digits = max(3L, getOption("digits") - 2L), ...) {
  by <- capitalize(x$by %||% "term")
  n <- attr(x, "n", exact = TRUE)
  v <- attr(x, "variance", exact = TRUE)
  cat("\nSensitivity Indices by ", by ," (", add_s(n, "Observation"), ")\n", sep = "")
  cat("\nTotal Variance: ", format(v, digits = digits), "\n", sep = "")
  cat("\nSensitivity:\n")
  print.data.frame(x$sensitivity, digits = digits, ...)
  invisible(x)
}


#' @exportS3Method base::print
#'
print.midsens <- function(x, digits = max(3L, getOption("digits") - 2L), n = 20L, ...) {
  first <- x[[1L]]
  by <- capitalize(first$by %||% "term")
  nobs <- attr(first, "n", exact = TRUE)
  cat("\nSensitivity Indices by ", by, " (", add_s(length(x), "Model"), ", ",
      add_s(nobs, "Observation"), ")\n", sep = "")
  cat("\nTotal Sensitivity:\n")
  smry <- summary(x)
  print.data.frame(utils::head(smry, n), digits = digits, ...)
  invisible(x)
}


#' @exportS3Method base::summary
#'
summary.midsen <- function(object, ...) {
  object$sensitivity
}


#' @exportS3Method base::summary
#'
summary.midsens <- function(object, ...) {
  summarize_midlist(
    object = object, shape = "wide",
    dfname = "sensitivity", keycol = "term", valcol = "total",
    keys = "term", fill = NA_real_
  )
}


#' @exportS3Method base::as.data.frame
#'
as.data.frame.midsen <- function(x, row.names = NULL, optional = FALSE, ...) {
  x$sensitivity
}


#' @exportS3Method base::as.data.frame
#'
as.data.frame.midsens <- function(x, row.names = NULL, optional = FALSE, ...) {
  summarize_midlist(
    object = x, shape = "long",
    dfname = "sensitivity", keycol = "term", valcol = "total",
    keys = "term"
  )
}
