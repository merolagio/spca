#' Computes Principal Components
#'
#' Compute a principal component analysis (PCA) and return the result as an
#' \code{spca} object, so that it can be used with \code{spca} methods.
#'
#' @param M A data matrix, correlation matrix, or covariance matrix. #input
#' @param n_comps \code{[NULL]} An integer scalar or \code{NULL}. Number of
#'   components to retain. If \code{NULL}, all components are retained up to the
#'   maximum allowed by the selected backend. #components
#' @param center_data \code{[FALSE]} A logical value. If \code{TRUE}, center
#'   variables to zero mean. If \code{M} is detected as a data matrix and any
#'   column mean is nonzero, centering is performed automatically.
#'   #preprocessing
#' @param scale_data \code{[FALSE]} A logical value. If \code{TRUE}, scale
#'   variables. #preprocessing
#' @param fat_matrix \code{[NULL]} A logical value or \code{NULL}. If
#'   \code{NULL}, the backend is selected automatically: data matrices with
#'   \eqn{n < p} use the fat backend and all other inputs use the tall backend.
#'   If \code{TRUE}, request the fat backend. If \code{FALSE}, use the tall
#'   backend. Covariance and correlation matrices always use the tall backend.
#'   #computation
#' @param screeplot \code{[FALSE]} A logical value. If \code{TRUE}, produce a
#'   scree plot. #plot #pca_diagnostics
#' @param qq_plot \code{[FALSE]} A logical value. If \code{TRUE}, produce a
#'   Wachter qq-plot with \code{\link{diagnostic_plot}}. #plot #pca_diagnostics
#' @param combine_plots \code{[FALSE]} Combine the scree and QQ plots
#'   side by side. Both plots must be enabled. Otherwise a warning is
#'   issued and only enabled plots are shown. #plot #pca_diagnostics
#' @param n_obs \code{[NULL]} An integer scalar or \code{NULL}. Number of rows
#'   in the original data set. Required when \code{qq_plot = TRUE} and \code{M}
#'   is a covariance or correlation matrix. If not available, the Wachter
#'   qq-plot cannot be produced. #pca_diagnostics
#' @param neigen_toplot \code{[NULL]} An integer scalar or \code{NULL}. Number
#'   of eigenvalues to show in diagnostic plots. If \code{NULL}, all available
#'   eigenvalues are shown. #components #pca_diagnostics
#' @param cor \code{[TRUE]} A logical value; the diagnostic plot uses
#'   \code{common_var} for the Marchenko--Pastur quantiles. #pca_diagnostics
#' @param common_var \code{[NULL]} A positive numeric scalar or \code{NULL}.
#'   Common population variance assumed for the Wachter qq-plot. Required when
#'   \code{qq_plot = TRUE} and \code{cor = FALSE}. When \code{cor = TRUE}, the
#'   reference variance is set to 1. #pca_diagnostics
#' @param pm \code{[TRUE]} Use Spectra for partial fits. With \code{FALSE}
#'   or all components requested, use a full eigendecomposition. #computation
#' @param eigenvalues \code{[NULL]} An \code{\link{eigvals}()} result or its
#'   numeric eigenvalue vector, in decreasing order, from the same matrix
#'   with identical preprocessing. #input #pca_diagnostics
#' @param eps_pm \code{[1e-4]} Ignored; kept for backward compatibility. Spectra
#'   uses a fixed tolerance of \code{1e-10}. #computation
#' @param maxiter_pm \code{[1000]} Ignored; kept for backward compatibility.
#'   #computation
#'
#' @return An \code{pca_object} which is the same as an \code{\link{spca_object}} with an additional \code{eigenvalues} vector
#'  containing the eigenvalues of the covariance (or correlation) matrix and
#'  \code{n_obs} stores the number of observations, if a data
#'  matrix is passed, or NULL. Partial fits without plots or supplied
#'  eigenvalues store only the leading eigenvalues. Otherwise the spectrum
#'  is retained up to the maximum data rank.
#'
#' @details \code{n_comps} controls how many components are retained in the
#' returned object.
#' For a data matrix \eqn{X} (centred, and scaled if requested), the
#'   eigenvalues are those of the covariance matrix \eqn{X'X/(n - 1)}, or of
#'   the correlation matrix if the data are scaled.
#' The tall backend computes PCA from the covariance or
#'   correlation matrix, so passing this saves its computation from the data
#'   matrix. If a covariance or correlation matrix is passed, the scores
#'   cannot be computed and are returned as \code{NULL}.
#' The fat backend computes PCA in row space and converts the retained
#'  eigenvectors back to variable weights.
#'
#' Either diagnostic uses the supplied spectrum or computes all eigenvalues
#' without additional eigenvectors when needed. Spectra still computes the
#' requested eigenpairs. If it fails to converge, a warning is issued and
#' the full decomposition is used.
#'
#' @examples
#' data(holzinger)
#' ho_pca = pca(holzinger, n_comps = 4, screeplot = TRUE,
#'              n_obs = 144, qq_plot = TRUE, pm = FALSE)
#' summary(ho_pca)
#' @family pca
#' @export
pca = function(M, n_comps = NULL, center_data = FALSE, scale_data = FALSE,
               fat_matrix = NULL, screeplot = FALSE, qq_plot = FALSE,
               n_obs = NULL, neigen_toplot = NULL, cor = TRUE,
               common_var = NULL, pm = TRUE, eps_pm = 1e-4, maxiter_pm = 1000,
               combine_plots = FALSE, eigenvalues = NULL) {

  # validation ==========

  vbool = validate_booleans(center_data = center_data,
                            scale_data = scale_data,
                            screeplot = screeplot,
                            qq_plot = qq_plot,
                            combine_plots = combine_plots,
                            pm = pm)

  if (!vbool) {
    stop("wrong input for boolean argument")
  }

  if (!is.null(fat_matrix) &&
      (!is.logical(fat_matrix) || length(fat_matrix) != 1 || is.na(fat_matrix)))
    stop("fat_matrix must be TRUE, FALSE, or NULL")

  if (!is.numeric(eps_pm) || length(eps_pm) != 1 ||
      is.na(eps_pm) || eps_pm <= 0)
    stop("eps_pm must be a positive scalar")
  if (!is.numeric(maxiter_pm) || length(maxiter_pm) != 1 ||
      is.na(maxiter_pm) || maxiter_pm < 1)
    stop("maxiter_pm must be a positive scalar")

  if (any(is.na(M)))
    stop("The data matrix cannot contain missing values")

  if (is.data.frame(M))
    M = as.matrix(M)
  if (!is.matrix(M))
    stop("M must be a matrix")

  n = nrow(M)
  p = ncol(M)

  is_datamatrix_M = FALSE
  if ((nrow(M) != p) || !is_symmetric_fast(M)) {
    is_datamatrix_M = TRUE
    n_obs = nrow(M)
  }

  # maximum data rank
  if (is_datamatrix_M)
    rank_M = min((nrow(M) - 1), ncol(M))
  else
    rank_M = nrow(M)

  if (is.null(fat_matrix)) {
    fat_matrix = (is_datamatrix_M && (n < p))
    if (fat_matrix)
      message("fat_matrix = NULL selected the fat backend because M is
              a data matrix with n < p")
  }

  if (is_datamatrix_M) {
    if (!is.null(colnames(M)))
      var_names = colnames(M)
    else
      var_names = paste0("V", seq_len(ncol(M)))
  } else {
    if (!is.null(colnames(M)))
      var_names = colnames(M)
    else
      if (!is.null(rownames(M)))
        var_names = rownames(M)
      else
        var_names = paste0("V", seq_len(ncol(M)))
  }

  if (fat_matrix) {
    if (!is_datamatrix_M) {
      warning("fat_matrix = TRUE ignored because the input is a covariance/
              correlation matrix; using the tall backend")
      use_fat_backend = FALSE
    } else if (n < p) {
      use_fat_backend = TRUE
    } else {
      message("fat_matrix = TRUE ignored because the data matrix is not fat;
              using the tall backend")
      use_fat_backend = FALSE
    }
  } else {
    use_fat_backend = FALSE
    if (is_datamatrix_M && (n < p))
      warning("fat_matrix = FALSE forces the tall backend on a fat data matrix;
              X'X may be singular")
  }

  max_comps = if (use_fat_backend) n else p
  if (is.null(n_comps))
    n_comps = max_comps
  if ((n_comps > max_comps) || (n_comps <= 0)) {
    warning(paste("incorrect value for n_comps in pca, set to", max_comps))
    n_comps = max_comps
  }

  if (!is.numeric(n_obs) && qq_plot) {
    warning("qq-plot cannot be produced because n_obs is not available")
    qq_plot = FALSE
    combine_plots = FALSE
  }

  if (is_datamatrix_M) {
    # data matrix must be column mean centered
    if (any(abs(colMeans(M)) > 1e-6))
      center_data = TRUE
    if (center_data || scale_data) {
      M = standardize_data(M, center_data, scale_data)
    }
  }

  # computation========

  pcout = pcaC(M = M,
               ncomps = as.integer(n_comps),
               data_matrix = is_datamatrix_M,
               fat_matrix = use_fat_backend,
               PM = pm,
               epsPM = eps_pm,
               maxiterPM = as.integer(maxiter_pm))

  if (inherits(eigenvalues, "eigvals")) {
    if (!isTRUE(eigenvalues$n_vars == p) ||
        (is_datamatrix_M && !isTRUE(eigenvalues$n_obs == n)))
      stop("eigvals dimensions do not match M")
    eigenvalues = eigenvalues$eigenvalues
  }
  if (!is.null(eigenvalues)) {
    if (!is.numeric(eigenvalues) || !is.null(dim(eigenvalues)) ||
        length(eigenvalues) < rank_M || length(eigenvalues) > min(n, p) ||
        any(!is.finite(eigenvalues)) || is.unsorted(-eigenvalues))
      stop("eigenvalues must contain the complete spectrum in decreasing order")
    k = seq_len(min(rank_M, n_comps))
    if (!isTRUE(all.equal(as.numeric(eigenvalues[k]),
                          as.numeric(pcout$eigenvalues[k]), tolerance = 1e-7)) ||
        !isTRUE(all.equal(sum(eigenvalues), as.numeric(pcout$totvar),
                          tolerance = 1e-7)))
      stop("eigenvalues do not match M. Check the data and preprocessing.")
    pcout$eigenvalues = eigenvalues
  } else if ((screeplot || qq_plot) && length(pcout$eigenvalues) < rank_M) {
    pcout$eigenvalues = eigvalsC(M, data_matrix = is_datamatrix_M)$eigenvalues
  }

  # output   ====
  weights = pcout$weights
  rownames(weights) = var_names
  colnames(weights) = paste0("PC", seq_len(ncol(weights)))

  contributions = scale_columns(weights[, 1:n_comps, drop = FALSE],
                                1, rep(1, n_comps))
  rownames(contributions) = var_names
  colnames(contributions) = paste0("PC", seq_len(ncol(contributions)))

  weights_list = lapply(1:n_comps, function(i, x) x[, i],
                         x = weights[, 1:n_comps, drop = FALSE])

  vexp = pcout$vexpPC

  out = list(weights = weights[, 1:n_comps, drop = FALSE],
             contributions = contributions,
             n_comps = n_comps,
             cardinality = rep(p, n_comps),
             vexp = vexp,
             vexp_pc = vexp,
             cvexp = cumsum(vexp),
             rvexp = rep(1, n_comps),
             rcvexp = rep(1, n_comps),
             cor_with_pc= rep(1, n_comps),
             tot_var = pcout$totvar,
             weights_list = weights_list,
             indices = as.list(rep(list(1:p), n_comps)),
             eigenvalues = pcout$eigenvalues[
               seq_len(min(rank_M, length(pcout$eigenvalues)))],
             n_obs = n_obs
  )
  if (is_datamatrix_M) {
    out$scores = pcout$scores
    colnames(out$scores) = paste0("Comp", 1:n_comps)
  }
  out$spc_cor = diag(out$n_comps)

  class(out) = c("pca", "spca", "list")

  # plots =============

  if (screeplot || qq_plot || combine_plots) {

    if (is.null(neigen_toplot))
      neigen_toplot = length(out$eigenvalues)
    if (neigen_toplot < 2) {
      warning(paste("neigen_toplot must be greater than 1, setting it to",
                    length(out$eigenvalues)))
      neigen_toplot = length(out$eigenvalues)
    }
    if (neigen_toplot > length(out$eigenvalues)) {
      warning(paste("neigen_toplot exceeds the number of available eigenvalues;
                    setting it to",
                    length(out$eigenvalues)))
      neigen_toplot = length(out$eigenvalues)
    }

    diagnostic_plot(out, screeplot = screeplot, qq_plot = qq_plot,
                    combine_plots = combine_plots,
                    n_plot = neigen_toplot, n_obs = n_obs, cor = cor,
                    common_var = common_var)
  }
  out$method = "PCA"
  out$call = match.call()
  out
}

#' Theme for PCA Diagnostic Plots
#'
#' Return the ggplot2 theme used by the PCA diagnostic plots.
#'
#' @param base_size \code{[12]} A numeric scalar. Base font size. #plot #format
#' @param base_family \code{[""]} A character scalar. Base font family.
#'   #plot #format
#'
#' @return A ggplot2 theme object.
#' @noRd
theme_pca = function(base_size = 12, base_family = "") {
  ggplot2::theme_minimal(base_size = base_size,
                         base_family = base_family) +
    ggplot2::theme(
      panel.grid.minor = ggplot2::element_blank(),
      plot.title.position = "plot",
      legend.position = "bottom",
      panel.background = element_rect(colour = "black")
    )
}
