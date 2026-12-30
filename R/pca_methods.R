#' Test for PCA Objects
#'
#' Check whether an object has class \code{pca} and contains the core
#' elements produced by \code{pca()}.
#'
#' @param x An object to test. #input
#'
#' @details Performs a lightweight check of the class and the presence of
#' core elements. It does not validate their values or dimensions.
#' Scores and the number of observations are not required because they
#' may be unavailable for covariance-matrix input.
#'
#' @return A logical value: \code{TRUE} if the required class and core
#' elements are present, and \code{FALSE} otherwise.
#'
#' @examples
#' data(holzinger)
#' ho_pca = pca(holzinger, n_comps = 2, screeplot = FALSE, qq_plot = FALSE)
#' is.pca(ho_pca)
#' @family pca
#' @export
is.pca = function(x) {
  inherits(x, "pca") &&
    is.list(x) &&
    (!is.null(x$weights) || !is.null(x$loadings)) &&
    !is.null(x$contributions) &&
    !is.null(x$vexp) &&
    !is.null(x$vexp_pc) &&
    !is.null(x$cvexp) &&
    !is.null(x$rvexp) &&
    !is.null(x$rcvexp) &&
    !is.null(x$n_comps) &&
    !is.null(x$cardinality) &&
    (!is.null(x$weights_list) || !is.null(x$loadings_list)) &&
    !is.null(x$indices) &&
    !is.null(x$eigenvalues) &&
    !is.null(x$cor_with_pc) &&
    !is.null(x$tot_var) &&
    !is.null(x$spc_cor)
}
#foreign generic====================
#' @describeIn print.spca A \code{pca} object is printed identically to an
#'   \code{spca} object.
#' @family pca
#' @exportS3Method
print.pca = function(x, ...) {
  print.spca(x, ...)
}

#' @describeIn plot.spca A \code{pca} object is plotted identically to an
#'   \code{spca} object.
#' @family pca
#' @exportS3Method
plot.pca = function(x, ...) 
{
  plot.spca(x, ...)
}

#' @describeIn summary.spca Summarize a \code{pca} object using the shared
#'   summary method.
#' @exportS3Method
summary.pca = function(
    object, ...) {
  summary.spca(object, ...)
}

#diagnostic plots=================
#' Scree and Wachter QQ plots
#'
#' Plot eigenvalues against component order or against theoretical
#' Marchenko--Pastur quantiles. The QQ plot requires the full spectrum.
#' Use \code{pca(..., pm = FALSE)} or \code{eigvals()} to obtain it.
#' @param x A fitted \code{pca} or \code{eigvals} object. #input
#' @param screeplot \code{[TRUE]} Include a scree plot. #plot #pca_diagnostics
#' @param qq_plot \code{[FALSE]} Include a Wachter QQ plot.
#'   #plot #pca_diagnostics
#' @param combine_plots \code{[FALSE]} Show both panels side by side,
#'   provided both are enabled. Otherwise a warning is issued and only
#'   enabled plots are shown. #plot #pca_diagnostics
#' @param n_plot \code{[NULL]} Number of leading eigenvalues to plot.
#'   The default uses all available eigenvalues. #components
#' @param n_fitline \code{[NULL]} A positive value fits the QQ line to that many trailing
#'   points. Negative values exclude that many leading points.
#'   Zero or \code{NULL} omits the line. #pca_diagnostics
#' @param n_obs \code{[NULL]} Observation count for the QQ plot. Supply it
#'   for covariance or correlation input if absent from the fit.
#'   #pca_diagnostics
#' @param cor \code{[TRUE]} Use the correlation matrix reference distribution.
#'   #pca_diagnostics
#' @param common_var \code{[NULL]} Common population variance required for
#'   covariance matrices when \code{cor = FALSE}. #pca_diagnostics
#' @param addtitle \code{[TRUE]} Include panel titles. #labels
#' @param show_plot \code{[TRUE]} Print the requested plots. #plot #output
#' @param return_plot \code{[FALSE]} Return the plots for customization.
#'   #plot #output
#' @param n_vars \code{[NULL]} Variable count for the QQ plot. #pca_diagnostics
#' @param gamma \code{[NULL]} Aspect ratio for the QQ plot. #pca_diagnostics
#' @param ylab \code{["eigenvalues"]} Scree plot vertical axis label. #labels
#' @param ... Additional arguments passed to the diagnostic method.
#' @return With \code{return_plot = TRUE}, a ggplot for a single panel,
#'   a list named \code{screeplot} and \code{qq_plot} for separate plots,
#'   or a patchwork object for combined plots. With no plots requested
#'   or no return requested, invisibly returns \code{NULL}, except that
#'   \code{plot.eigvals} returns \code{x} invisibly by default.
#' @examples
#' fit = eigvals(holzinger, n_obs = 144, screeplot = FALSE)
#' diagnostic_plot(fit)
#' diagnostic_plot(fit, screeplot = FALSE, qq_plot = TRUE)
#' pl = diagnostic_plot(fit, qq_plot = TRUE, combine_plots = TRUE,
#'                      show_plot = FALSE,
#'                      return_plot = TRUE)
#' @family pca
#' @export
diagnostic_plot = function(x, ...) UseMethod("diagnostic_plot")

#' @rdname diagnostic_plot
#' @family pca
#' @exportS3Method
diagnostic_plot.pca = function(x, screeplot = TRUE, qq_plot = FALSE,
                               combine_plots = FALSE, n_plot = NULL,
                               n_fitline = NULL, n_obs = NULL, cor = TRUE,
                               common_var = NULL, addtitle = TRUE,
                               show_plot = TRUE, return_plot = FALSE,
                               n_vars = NULL, gamma = NULL, ylab = "eigenvalues", ...) {
  validate_booleans(screeplot = screeplot, qq_plot = qq_plot,
                    combine_plots = combine_plots, addtitle = addtitle,
                    show_plot = show_plot, return_plot = return_plot)
  if (length(list(...))) stop("Unused arguments to diagnostic_plot", call. = FALSE)
  panels = list()
  if (combine_plots && (!screeplot || !qq_plot)) {
    disabled = c("screeplot", "qq_plot")[!c(screeplot, qq_plot)]
    reason = sprintf("%s is not produced with %s = FALSE", disabled, disabled)
    warning("cannot combine figures because ", paste(reason, collapse = " and "),
            call. = FALSE)
    combine_plots = FALSE
  }
  if (screeplot) {
    panels$screeplot = scree_plot(x, n_plot = n_plot, ylab = ylab,
                                  addtitle = addtitle, show_plot = FALSE,
                                  return_plot = TRUE)
  }
  if (qq_plot)
    panels$qq_plot = mp_qqplot(x, n_vars = n_vars, gamma = gamma,
                               n_obs = n_obs, cor = cor, common_var = common_var,
                               n_plot = n_plot, n_fitline = n_fitline,
                               addtitle = addtitle, show_plot = FALSE,
                               return_plot = TRUE)
  if (!length(panels)) return(invisible(NULL))
  if (combine_plots)
    panels = list(patchwork::wrap_plots(panels, nrow = 1))
  if (show_plot) for (panel in panels) print(panel)
  if (!return_plot) return(invisible(NULL))
  if (length(panels) == 1L) panels[[1L]] else panels
}
#' @family pca
#' @rdname diagnostic_plot
#' @exportS3Method
diagnostic_plot.eigvals = diagnostic_plot.pca

# local generic============
#' @describeIn aggregate_by_group Aggregate a \code{pca} object by group.
#' @param ... Additional arguments passed to \code{aggregate_by_group.spca}.
#' @exportS3Method
aggregate_by_group.pca = function(object, ...) {
  aggregate_by_group.spca(object, ...)
}

#' @describeIn show_weights The weights or contributions of a \code{pca} object are shown 
#'   identically those of an \code{spca} object.
#' @exportS3Method
show_weights.pca = function(object, ...) {
  show_weights.spca(object, ...)
}

#' @describeIn change_sign Change component signs in a \code{pca} object.
#' @param ... Additional arguments passed to \code{change_sign.spca}.
#' @exportS3Method
change_sign.pca = function(object, ...) {
  change_sign.spca(object, ...)
}


#specific to pca objects===============
#' PCA Diagnostic qqplot
#'
#' Produce a qq-plot comparing the eigenvalues of a fitted PCA with
#' Marchenko--Pastur theoretical quantiles.
#'
#' This diagnostic relies on Marchenko--Pastur theory for the null
#' eigenvalue distribution of a (possibly high-dimensional) sample
#' covariance matrix, and is therefore only meaningful for objects of
#' class `"eigvals"` (returned by [eigvals()]) and `"pca"` (returned by
#' [pca()]). It does not apply
#' to sparse fits returned by [spca()] (class `"spca"`), for which the
#' reference distribution does not hold; no method is defined for that
#' class, so calling it on such an object raises the standard
#' "no applicable method" error rather than producing a plot.
#'
#' The qq-plot needs all eigenvalues. A `"pca"` object computed with the
#' Spectra solver (`pca(..., pm = TRUE)` with fewer components than the
#' rank) contains only the leading eigenvalues, and an error is raised.
#'
#' @param pca_fit An object of class `"eigvals"`, as returned by
#'   [eigvals()], or of class `"pca"`, as returned by [pca()].
#' @param n_vars \code{[NULL]} An integer scalar or `NULL`. Number of variables.
#'   If `NULL`, obtain it from `pca_fit$n_vars` for `"eigvals"` objects or from
#'   the number of rows of `pca_fit$weights` for `"pca"` objects.
#' @param n_obs \code{[NULL]} An integer scalar or `NULL`. Number of
#'   observations. If `NULL`, obtain it from `pca_fit$n_obs`.
#' @param gamma \code{[NULL]} A positive numeric scalar or `NULL`. Ratio of
#'   observations to variables. If `NULL`, use `n_obs / n_vars`.
#' @param cor \code{[TRUE]} A logical scalar. If `TRUE`, use the
#'   correlation-matrix reference: set `common_var = 1` and scale the
#'   theoretical quantiles to sum to `n_vars`. If `FALSE`, retain the covariance
#'   scale specified by `common_var`.
#' @param common_var \code{[NULL]} A positive numeric scalar or `NULL`. Assumed
#'   common population variance for the Marchenko--Pastur quantiles. Required
#'   when `cor = FALSE`; set to 1 when `cor = TRUE`.
#' @param n_plot \code{[NULL]} An integer scalar or `NULL`. Number of leading
#'   eigenvalues. If `NULL`, use all stored or supplied eigenvalues.
#' @param n_fitline \code{[NULL]} An integer scalar or `NULL`. \code{NULL} or
#'   zero omits the line. If positive, fit a line using the last `n_fitline`
#'   points. If negative, exclude the largest `abs(n_fitline)` points.
#' @param addtitle \code{[TRUE]} A logical scalar. Add a title.
#' @param show_plot \code{[TRUE]} A logical scalar. Print the plot.
#' @param return_plot \code{[FALSE]} A logical scalar. Return the plot.
#' @details
#' The Marchenko--Pastur distribution depends on the ratio of variables to
#' observations. The `gamma` argument uses its reciprocal, `n_obs / n_vars`,
#' as required by `RMTstat::qmp`. Both counts must be available, even when
#' `gamma` is supplied. The covariance reference assumes independent
#' variables with a common population variance.
#' With `cor = TRUE`, the theoretical quantiles are scaled to sum to
#' `n_vars`. A warning is issued if the stored eigenvalues do not sum to
#' `n_vars` within a tolerance of `1e-8 * n_vars`. This check assumes that
#' all nonzero eigenvalues are stored; it does not establish that the
#' original matrix is a correlation matrix.
#' With `cor = FALSE`, the quantiles retain the scale set by `common_var`.
#' A fitted line must use at least two of the plotted points.
#' @examples
#' data(holzinger)
#' ho_pca = pca(holzinger)
#' # from the screeplot we may choose to retain 4 components
#' # produce a Wachter qqplot fitting a line to all but the largest 
#' # 4 eigenvalues. 
#' # Since pca was fitted using the data matrix, the fit carries the number 
#' # of observations. Otherwise we would need to pass `n_obs` .
#' mp_qqplot(ho_pca, n_fitline = -4)
#' # The qq-plot indicates that the 4th eigenvalue is compatible 
#' # with that of a random matrix. 
#' 
#' @return If `return_plot = TRUE`, a `ggplot` object; otherwise `NULL`
#'   invisibly.
#' @family pca
#' @noRd
mp_qqplot = function(
    pca_fit, n_vars = NULL, n_obs = NULL, gamma = NULL, cor = TRUE,
    common_var = NULL, n_plot = NULL, n_fitline = NULL, addtitle = TRUE,
    show_plot = TRUE, return_plot = FALSE) {
  UseMethod("mp_qqplot")
}


#' @exportS3Method
mp_qqplot.pca = function(
    pca_fit, n_vars = NULL, n_obs = NULL, gamma = NULL, cor = TRUE,
    common_var = NULL, n_plot = NULL, n_fitline = NULL, addtitle = TRUE,
    show_plot = TRUE, return_plot = FALSE) {
  
  if (!is.pca(pca_fit))
    stop("pca_fit must be a valid pca object", call. = FALSE)

  if (length(pca_fit$eigenvalues) < pca_full_rank(pca_fit))
    stop("pca_fit contains only the leading eigenvalues, so the qq-plot cannot
         be produced. Refit with pca(..., pm = FALSE) or use eigvals().",
         call. = FALSE)

  if (is.null(n_vars))
    n_vars = nrow(.get_spca_weights(pca_fit))

  if (is.null(n_obs))
    n_obs = pca_fit$n_obs

  mp_qqplot_values(
    eigenvalues = pca_fit$eigenvalues, n_vars = n_vars, n_obs = n_obs,
    gamma = gamma, cor = cor, common_var = common_var, n_plot = n_plot,
    n_fitline = n_fitline, addtitle = addtitle, show_plot = show_plot,
    return_plot = return_plot, what = "pca_fit")
}

#' Number of Eigenvalues of a Complete PCA Spectrum
#'
#' The rank used by `pca()`: the number of variables, or one less than the
#' number of observations if smaller.
#'
#' @param pca_fit An object of class `"pca"`.
#' @return An integer scalar.
#' @noRd
pca_full_rank = function(pca_fit) {
  p = nrow(.get_spca_weights(pca_fit))
  if (is.null(pca_fit$n_obs))
    return(p)
  min(p, pca_fit$n_obs - 1)
}

#' Wachter qq-plot From a Vector of Eigenvalues
#'
#' Shared engine of the `mp_qqplot()` methods.
#'
#' @param eigenvalues A numeric vector of eigenvalues in decreasing order.
#' @param what \code{["pca_fit"]} A character scalar. Name of the object used in
#'   error messages.
#' @inheritParams mp_qqplot
#' @return See [mp_qqplot()].
#' @noRd
mp_qqplot_values = function(
    eigenvalues, n_vars, n_obs, gamma = NULL, cor = TRUE,
    common_var = NULL, n_plot = NULL, n_fitline = NULL, addtitle = TRUE,
    show_plot = TRUE, return_plot = FALSE, what = "pca_fit") {

  if (!is.numeric(eigenvalues) || !is.null(dim(eigenvalues)) ||
      length(eigenvalues) < 1L || anyNA(eigenvalues)) {
    stop(paste0("`", what, "$eigenvalues` must be a numeric vector without ",
                "missing values."),
         call. = FALSE)
  }

  if (is.null(n_vars) || length(n_vars) != 1L || !is.numeric(n_vars) ||
      !is.finite(n_vars) || n_vars < 1|| n_vars != floor(n_vars))
stop("n_vars must be a positive integer.", call. = FALSE)

  if (is.null(n_obs)) {
    stop(
      paste0("The number of observations is unavailable in `", what, "`. ",
             "Supply `n_obs` to produce a Wachter qq-plot."),
      call. = FALSE
    )
  }

  if (length(n_obs) != 1L || !is.numeric(n_obs) || !is.finite(n_obs) ||
      n_obs < 1 || n_obs != floor(n_obs)) {
    stop("`n_obs` must be a positive integer.", call. = FALSE)
  }

  if (is.null(gamma))
    gamma = n_obs / n_vars

  if (length(gamma) != 1L || !is.numeric(gamma) || !is.finite(gamma) ||
      gamma <= 0) {
    stop("`gamma` must be a positive numeric scalar.", call. = FALSE)
  }

  if (is.null(n_plot))
    n_plot = length(eigenvalues)

  if (length(n_plot) != 1L || !is.numeric(n_plot) || is.na(n_plot) ||
      n_plot < 1L  || n_plot != floor(n_plot) || n_plot > length(eigenvalues)) {
    stop("`n_plot` must be between 1 and the number of eigenvalues.",
         call. = FALSE)
  }

  validate_booleans(cor = cor)
  
  if (cor) {
    common_var = 1
    if (abs(sum((eigenvalues)) - n_vars) > 1e-8 * n_vars)
        warning("Eigenvalues do not sum to n_vars; check whether cor = TRUE is
                appropriate.")
    } else if (is.null(common_var)) {
    stop("For covariance matrices, supply common_var. The reference distribution
    assumes equal population variances.", call. = FALSE)
    }
  
  if (length(common_var) != 1L || !is.numeric(common_var) ||
      !is.finite(common_var) || common_var <= 0) {
    stop("`common_var` must be a positive numeric scalar.", call. = FALSE)
  }
  
  probs = ((n_vars - seq_len(n_vars) + 1) - 0.5) / n_vars
  mp_quantiles = RMTstat::qmp(p = probs, svr = gamma, var = common_var)
  
  if (cor)
    mp_quantiles = n_vars * mp_quantiles / sum(mp_quantiles)

  df = data.frame(
    expected = mp_quantiles[seq_len(n_plot)],
    observed = eigenvalues[seq_len(n_plot)]
  )

  pl = ggplot2::ggplot(df, ggplot2::aes(x = expected, y = observed)) +
    ggplot2::geom_point(size = 2, na.rm = TRUE) +
    theme_pca()

  if (!is.null(n_fitline)) {
    if (length(n_fitline) != 1L || !is.numeric(n_fitline) ||
        !is.finite(n_fitline) || n_fitline != floor(n_fitline))
      stop("n_fitline must be NULL or a finite integer.", call. = FALSE)
  }
  
  if (!is.null(n_fitline) && n_fitline != 0) {
    if (n_fitline < 0)
      n_fitline = n_plot + n_fitline

    if (n_fitline < 2L || n_fitline > n_plot) {
      stop("`n_fitline` selects fewer than 2 or more than `n_plot` points.",
           call. = FALSE)
    }

    fit_rows = seq.int(n_plot - n_fitline + 1L, n_plot)
    lmcoef = stats::coef(
      stats::lm(observed ~ expected, data = df[fit_rows, ])
    )
    pl = pl + ggplot2::geom_abline(
      intercept = lmcoef[[1L]], slope = lmcoef[[2L]], color = "blue",
      linewidth = 1.15, na.rm = TRUE
    )
  }

  if (addtitle) {
    pl = pl + ggplot2::labs(title = "Wachter qq-plot") +
      ggplot2::theme(plot.title = ggplot2::element_text(hjust = 0.5))
  }

  if (show_plot)
    print(pl)
  if (return_plot)
    return(pl)

  invisible(NULL)
}

#' S3 Method for Plotting PCA Eigenvalues in a Screeplot
#'
#' Plot the leading eigenvalues of a fitted PCA against component order.
#'
#' This diagnostic applies only to objects of class `"eigvals"` (returned
#' by [eigvals()]) and `"pca"` (returned by [pca()]). It does not apply to
#' sparse fits returned by
#' [spca()] (class `"spca"`); no method is defined for that class, so
#' calling it on such an object raises the standard "no applicable
#' method" error rather than producing a plot.
#'
#' A `"pca"` object computed with the Spectra solver (`pca(..., pm = TRUE)`
#' with fewer components than the rank) contains only the leading
#' eigenvalues; these are plotted with a warning.
#'
#' @param pca_fit An object of class `"eigvals"`, as returned by
#'   [eigvals()], or of class `"pca"`, as returned by [pca()].
#' @param n_plot \code{[NULL]} An integer scalar or `NULL`. Number of leading
#'   eigenvalues. If `NULL`, use all stored or supplied eigenvalues.
#' @param ylab \code{["eigenvalues"]} A character scalar. Y-axis label.
#' @param addtitle \code{[TRUE]} A logical scalar. Add a title.
#' @param show_plot \code{[TRUE]} A logical scalar. Print the plot.
#' @param return_plot \code{[FALSE]} A logical scalar. Return the plot.
#'
#' @examples
#' data(holzinger)
#' ho_pca = pca(holzinger, screeplot = FALSE)
#' # the screeplot can be produced from `pca` directly.
#' # It can be customized by saving it as a `ggplot` object 
#' myscreeplot = scree_plot(ho_pca, return_plot = TRUE)
#' myscreeplot  + ggplot2::geom_point(color = "red")
#' 
#' @return If `return_plot = TRUE`, a `ggplot` object; otherwise `NULL`
#'   invisibly.
#' @family pca
#' @noRd
scree_plot = function(
    pca_fit, n_plot = NULL, ylab = "eigenvalues", addtitle = TRUE,
    show_plot = TRUE, return_plot = FALSE) {
  UseMethod("scree_plot")
}

#' @exportS3Method
scree_plot.pca = function(
    pca_fit, n_plot = NULL, ylab = "eigenvalues", addtitle = TRUE,
    show_plot = TRUE, return_plot = FALSE) {

  
  if (!is.pca(pca_fit))
    stop("pca_fit must be a valid pca object", call. = FALSE)

  if (length(pca_fit$eigenvalues) < pca_full_rank(pca_fit))
    warning("pca_fit contains only the leading eigenvalues; the screeplot
            shows only these. Use pca(..., pm = FALSE) or eigvals() for all
            eigenvalues.", call. = FALSE)

  scree_plot_values(eigenvalues = pca_fit$eigenvalues, n_plot = n_plot,
                    ylab = ylab, addtitle = addtitle, show_plot = show_plot,
                    return_plot = return_plot, what = "pca_fit")
}

#' Screeplot From a Vector of Eigenvalues
#'
#' Shared engine of the `scree_plot()` methods.
#'
#' @param eigenvalues A numeric vector of eigenvalues in decreasing order.
#' @param what \code{["pca_fit"]} A character scalar. Name of the object used in
#'   error messages.
#' @inheritParams scree_plot
#' @return See [scree_plot()].
#' @noRd
scree_plot_values = function(
    eigenvalues, n_plot = NULL, ylab = "eigenvalues", addtitle = TRUE,
    show_plot = TRUE, return_plot = FALSE, what = "pca_fit") {

  if (!is.numeric(eigenvalues) || !is.null(dim(eigenvalues)) ||
      length(eigenvalues) < 1L || anyNA(eigenvalues)) {
    stop(paste0("`", what, "$eigenvalues` must be a numeric vector without ",
                "missing values."),
         call. = FALSE)
  }

  if (is.null(n_plot))
    n_plot = length(eigenvalues)

  if (length(n_plot) != 1L || !is.numeric(n_plot) || is.na(n_plot) ||
      n_plot < 1L || n_plot > length(eigenvalues)) {
    stop("`n_plot` must be between 1 and the number of eigenvalues.",
         call. = FALSE)
  }
  n_plot = as.integer(n_plot)

  df = data.frame(
    order = seq_len(n_plot),
    eigenvalue = eigenvalues[seq_len(n_plot)]
  )

  scree_pl = ggplot2::ggplot(
    df,
    ggplot2::aes(x = order, y = eigenvalue)) +
    ggplot2::geom_point(size = 2, na.rm = TRUE) +
    ggplot2::geom_line(na.rm = TRUE) +
    ggplot2::labs(y = ylab) +
    theme_pca() +
    scale_x_continuous(
      breaks = function(limits) {
        b <- scales::breaks_pretty(n = 6)(limits)
        b[abs(b - round(b)) < 1e-8]
      },
      minor_breaks = NULL
    )

  if (addtitle) {
    scree_pl = scree_pl + ggplot2::labs(title = "Screeplot") +
      ggplot2::theme(plot.title = ggplot2::element_text(hjust = 0.5))
  }

  if (show_plot)
    print(scree_pl)
  if (return_plot)
    return(scree_pl)

  invisible(NULL)
}
