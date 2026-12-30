#' Validate Inputs for SPCA
#'
#' Check user inputs for \code{spca()}. This helper verifies that supplied
#' values have admissible types, lengths, and ranges. It does not assign
#' defaults, parse character options for C++, choose the backend, change index
#' bases, or modify the data matrix; those steps are handled in \code{spca()}.
#'
#' @param M A numeric matrix or data frame. This can be a data matrix or a
#'   covariance/correlation matrix and must not contain missing values.
#' @param alpha A numeric scalar in \eqn{(0, 1]} or \code{NULL}. Target retained
#'   proportion used by variable selection.
#' @param n_comps A nonnegative integer scalar or \code{NULL}. Number of
#'   components to compute.
#' @param ncomp_by_cvexp A numeric scalar in \eqn{(0, 1]} or \code{NULL}.
#'   Target cumulative variance explained used to determine the number of
#'   components. At least one of \code{n_comps} and \code{ncomp_by_cvexp} must
#'   be supplied.
#' @param method A character vector or \code{NULL}. The first element must start
#'   with \code{"u"}, \code{"c"}, or \code{"p"}.
#' @param var_selection A character vector or \code{NULL}. The first element
#'   must start with \code{"f"}, \code{"b"}, or \code{"s"}.
#' @param objective A character vector or \code{NULL}. The first element must
#'   start with \code{"r"} or \code{"c"}.
#' @param intensive A logical scalar or \code{NULL}.
#' @param fat_matrix A logical scalar or \code{NULL}.
#' @param fixed_index_list A list of numeric or integer vectors, a factor, or
#'   \code{NULL}. Each list element gives the fixed variable indices for the
#'   corresponding component. A \code{NULL} or empty element requests variable
#'   selection for that component. Indices are 1-based.
#' @param fixed_cardinality \code{[NULL]} Optional number of selected variables
#'   per component.
#' @param center_data A logical scalar or \code{NULL}.
#' @param scale_data A logical scalar or \code{NULL}.
#' @param pm_weights A logical scalar or \code{NULL}.
#' @param eps_pm_weights A positive numeric scalar or \code{NULL}.
#' @param maxiter_pm_weights A positive integer scalar or \code{NULL}.
#' @param pm_varsel A logical scalar or \code{NULL}.
#' @param eps_pm_varsel A positive numeric scalar or \code{NULL}.
#' @param maxiter_pm_varsel A positive integer scalar or \code{NULL}.
#'
#' @return Invisibly returns \code{TRUE} if all inputs are valid; otherwise,
#'   throws an error.
#' @noRd

validate_spca_inputs = 
  function(M,
           alpha,
           n_comps,
           ncomp_by_cvexp,
           method,
           var_selection,
           objective,
           intensive,
           fat_matrix,
           fixed_index_list,
           fixed_cardinality = NULL,
           center_data,
           scale_data,
           pm_weights,
           eps_pm_weights,
           maxiter_pm_weights,
           pm_varsel,
           eps_pm_varsel,
           maxiter_pm_varsel) {
    
    validate_no_na(
    alpha = alpha,
    n_comps = n_comps,
    ncomp_by_cvexp = ncomp_by_cvexp,
    method = method,
    var_selection = var_selection,
    objective = objective,
    intensive = intensive,
    fat_matrix = fat_matrix,
    fixed_index_list = fixed_index_list,
    center_data = center_data,
    scale_data = scale_data,
    pm_weights = pm_weights,
    eps_pm_weights = eps_pm_weights,
    maxiter_pm_weights = maxiter_pm_weights,
    pm_varsel = pm_varsel,
    eps_pm_varsel = eps_pm_varsel,
    maxiter_pm_varsel = maxiter_pm_varsel,
    fixed_cardinality = fixed_cardinality
  )
  
  validate_booleans_or_null(
    intensive = intensive,
    fat_matrix = fat_matrix,
    center_data = center_data,
    scale_data = scale_data,
    pm_weights = pm_weights,
    pm_varsel = pm_varsel
  )
  #data or covariance matrix
  if (is.null(M))
    stop("M cannot be NULL", call. = FALSE)
  
  if (!is.matrix(M) && !is.data.frame(M))
    stop("M must be a matrix or data.frame", call. = FALSE)
  
  if (is.data.frame(M) && !all(vapply(M, is.numeric, logical(1))))
    stop("all columns of M must be numeric", call. = FALSE)
  
  if (is.matrix(M) && !is.numeric(M))
    stop("M must be numeric", call. = FALSE)
  
  if (length(dim(M)) != 2)
    stop("M must be two-dimensional", call. = FALSE)
  
  if (anyNA(M))
    stop("M cannot contain missing values", call. = FALSE)
  
  p = ncol(M)
  
  #alpha    
  if (!is.null(alpha)) {
    if (!is.numeric(alpha) || length(alpha) != 1 || is.na(alpha) ||
        (alpha <= 0) || (alpha > 1))
      stop("alpha must be NULL or a numeric scalar in (0, 1]", call. = FALSE)
  }
  
  #n_comps    
  if (!is.null(n_comps)) {
    if (!is_int(n_comps) || length(n_comps) != 1 || (n_comps < 0))
      stop("n_comps must be NULL or a nonnegative integer scalar", call. = FALSE)
  }
  #n_comp_by_cvexp   
  if (!is.null(ncomp_by_cvexp)) {
    if (!is.numeric(ncomp_by_cvexp) || length(ncomp_by_cvexp) != 1 ||
        is.na(ncomp_by_cvexp) || (ncomp_by_cvexp <= 0) ||
        (ncomp_by_cvexp > 1))
      stop("n_comp_by_cvexp must be NULL or a numeric scalar in (0, 1]", call. = FALSE)
  }
  
  
  if (is.null(n_comps) && is.null(ncomp_by_cvexp))
    stop("specify either n_comps or ncomp_by_cvexp", call. = FALSE)
  if (!is.null(method)) {
    if (!is.character(method) || length(method) < 1 || anyNA(method))
      stop("method must be NULL or a character vector without missing values",
           call. = FALSE)
    
    if (!(tolower(substr(trimws(method[1]), 1, 1)) %in% c("c", "p", "u")))
      stop("method must start with one of c, p or u", call. = FALSE)
  }
  
  
  #variable selection   
  if (!is.null(var_selection)) {
    if (!is.character(var_selection) || (length(var_selection) < 1) ||
        anyNA(var_selection))
      stop("var_selection must be NULL or a character vector", call. = FALSE)
    
    var_selection_check = tolower(substr(trimws(var_selection[1]), 1, 1))
    if (!(var_selection_check %in% c("f", "b", "s")))
      stop("var_selection must start with one of f, b, or s", call. = FALSE)
  }
  # objective  
  if (!is.null(objective)) {
    if (!is.character(objective) || (length(objective) < 1) ||
        anyNA(objective))
      stop("objective must be NULL or a character vector", call. = FALSE)
    
    stop_check = tolower(substr(trimws(objective[1]), 1, 1))
    if (!(stop_check %in% c("r", "c")))
      stop("objective must start with one of r or c", call. = FALSE)
  }
  #intensive  
  if (!is.null(intensive) && !is_boolean(intensive))
    stop("intensive must be NULL, TRUE, or FALSE", call. = FALSE)
  
  #fixed indices
  if (!is.null(fixed_index_list)) {
    
    if (!(is.list(fixed_index_list) || is.factor(fixed_index_list))) {
      stop("fixed_index_list must be NULL, a list indexing the variables 
        in each group or a factor",
           call. = FALSE)
    }
    
    if (is.list(fixed_index_list)) {
      fixed_index_list_check = fixed_index_list
      if (!is.null(n_comps) && n_comps > 0L &&
          length(fixed_index_list_check) > n_comps)
        fixed_index_list_check = fixed_index_list_check[seq_len(n_comps)]

      for (j in seq_along(fixed_index_list_check)) {
        ind_j = fixed_index_list_check[[j]]
        if (is.null(ind_j) || length(ind_j) == 0L)
          next
        if (!is.numeric(ind_j) || !is.atomic(ind_j))
          stop("each nonempty element of fixed_index_list must be a numeric or integer vector",
               call. = FALSE)
        if (any(!is.finite(ind_j)) || any(ind_j != floor(ind_j)))
          stop("fixed_index_list must contain finite integer-valued indices",
               call. = FALSE)
        if (any(ind_j < 1L) || any(ind_j > p))
          stop("fixed_index_list indices must be between 1 and the number of variables",
               call. = FALSE)
      }
    } else {
      if (length(fixed_index_list) != p)
        stop("a factor supplied as fixed_index_list must have one entry per variable",
             call. = FALSE)
    }
  }
  
  #center and scale data  
  if (!is.null(center_data) && !is_boolean(center_data))
    stop("center_data must be NULL, TRUE, or FALSE", call. = FALSE)
  
  if (!is.null(scale_data) && !is_boolean(scale_data))
    stop("scale_data must be NULL, TRUE, or FALSE", call. = FALSE)
  
  #power method  
  if (!is.null(pm_weights) && !is_boolean(pm_weights))
    stop("pm_weights must be NULL, TRUE, or FALSE", call. = FALSE)
  
  if (!is.null(eps_pm_weights)) {
    if (!is.numeric(eps_pm_weights) || length(eps_pm_weights) != 1 ||
        is.na(eps_pm_weights) || (eps_pm_weights <= 0))
      stop("eps_pm_weights must be NULL or a positive numeric scalar", call. = FALSE)
  }
  
  if (!is.null(maxiter_pm_weights)) {
    if (!is_int(maxiter_pm_weights) || length(maxiter_pm_weights) != 1 || (maxiter_pm_weights < 1))
      stop("maxiter_pm_weights must be NULL or a positive integer", call. = FALSE)
  }
  
  if (!is.null(pm_varsel) && !is_boolean(pm_varsel))
    stop("pm_varsel must be NULL, TRUE, or FALSE", call. = FALSE)
  
  if (!is.null(eps_pm_varsel)) {
    if (!is.numeric(eps_pm_varsel) || length(eps_pm_varsel) != 1 ||
        is.na(eps_pm_varsel) || (eps_pm_varsel <= 0))
      stop("eps_pm_varsel must be NULL or a positive numeric scalar", call. = FALSE)
  }
  
  if (!is.null(maxiter_pm_varsel)) {
    if (!is_int(maxiter_pm_varsel) || length(maxiter_pm_varsel) != 1 || (maxiter_pm_varsel < 1))
      stop("maxiter_pm_varsel must be NULL or a positive integer scalar", call. = FALSE)
  }
  
  if (!is.null(fixed_cardinality)) {
    if (!is.numeric(fixed_cardinality) || !is.null(dim(fixed_cardinality)) ||
        !length(fixed_cardinality) || any(!is.finite(fixed_cardinality)) ||
        any(fixed_cardinality != floor(fixed_cardinality)) ||
        any(fixed_cardinality < 1))
      stop("fixed_cardinality must contain positive integers", call. = FALSE)
    if (any(fixed_cardinality > p))
      stop("fixed_cardinality cannot exceed the number of variables", call. = FALSE)
    if (length(fixed_cardinality) > 1L &&
        (is.null(n_comps) || length(fixed_cardinality) != n_comps))
      stop("A vector fixed_cardinality requires one value per component and explicit n_comps",
           call. = FALSE)
  }

  invisible(TRUE)
}

#spca=========================
#' Compute LS-SPCA Components
#'
#' Compute least squares sparse principal components (LS-SPCA) from a data
#' matrix or from a covariance/correlation matrix.
#'
#' @param M A numeric matrix or data frame. If \code{M} is square, it is treated
#'   as a covariance/correlation matrix and the tall backend is used. Otherwise,
#'   \code{M} is treated as an \eqn{n \times p} data matrix. #input
#' @param n_comps \code{[NULL]} A nonnegative integer scalar or \code{NULL}.
#'   Number of components to compute. If \code{NULL}, \code{ncomp_by_cvexp} is
#'   used to determine the number of components. At least one of \code{n_comps}
#'   and \code{ncomp_by_cvexp} must be supplied. #components
#' @param alpha \code{[0.95]} A numeric scalar in \eqn{(0, 1]}. Target retained
#'   proportion used by variable selection. Ignored for stopping when
#'   \code{fixed_cardinality} is supplied. #selection #sparsity #vexp
#' @param ncomp_by_cvexp \code{[NULL]} A numeric scalar in \eqn{(0, 1]} or
#'   \code{NULL}. If \code{n_comps = NULL}, components are computed until
#'   cumulative variance explained reaches this value. #components #vexp
#' @param method \code{["cspca"]} A character vector. LS-SPCA variant. Accepted
#'   values are \code{"cspca"}, \code{"uspca"}, and \code{"pspca"}; only the
#'   first letter is used. #algorithm
#' @param var_selection \code{["fwd"]} A character vector. Variable-selection
#'   algorithm. Values starting with \code{"f"} use forward selection, values
#'   starting with \code{"b"} use backward elimination, and values starting with
#'   \code{"s"} use forward-stepwise selection. #selection #algorithm
#' @param objective \code{["cvexp"]} A character vector specifying the criterion
#'   for all components. Values starting with \code{"r"} use the
#'   squared-correlation criterion; values starting with \code{"c"} use
#'   cumulative variance explained. With fixed cardinality,
#'   \code{"r2"} is always used. #selection #algorithm
#' @param intensive \code{[FALSE]} A logical value. If \code{TRUE}, the tall
#'   backend uses intensive forward CVEXP selection. This option is not
#'   available for fat matrices and is silently disabled when
#'   \code{fixed_cardinality} is supplied. #selection #algorithm
#' @param fat_matrix \code{[NULL]} A logical value or \code{NULL}. If
#'   \code{NULL}, data matrices with more columns than rows use the fat backend,
#'   and all other inputs use the tall backend. If \code{TRUE}, the fat backend
#'   is requested. If \code{FALSE}, the tall backend is used. #computation
#' @param fixed_index_list \code{[NULL]} A list of integer-valued vectors, a
#'   factor, or \code{NULL}. Each list element gives the fixed variable indices
#'   for the corresponding component. A \code{NULL} or empty element requests
#'   variable selection for that component. A list of length one fixes only the
#'   first component; to fix a later component, include \code{NULL} or empty
#'   placeholders for the preceding components. Index sets may overlap and need
#'   not include every variable. Indices are 1-based. A factor remains available
#'   as a shorthand for assigning variables to component-specific groups.
#'   Duplicate indices within a component are removed with a warning. If the
#'   list is longer than the number of components, extra elements are ignored
#'   with a warning. #selection #sparsity #groups
#' @param fixed_cardinality \code{[NULL]} Optional number of variables to select
#'   per component. \code{NULL} uses the usual stopping criterion. Supply one
#'   positive integer for all components or a vector of positive integers, one
#'   per component in extraction order. A vector requires an explicit
#'   \code{n_comps}. A non-NULL value silently sets
#'   \code{objective = "r2"} and \code{intensive = FALSE}. #selection #sparsity
#' @param align_signs \code{[TRUE]} If \code{TRUE}, reverse the signs of weights
#'   and scores for components negatively correlated with their corresponding
#'   PCs. Zero correlations leave signs unchanged. #weights
#' @param center_data \code{[FALSE]} A logical value. If \code{TRUE}, center
#'   data-matrix columns before fitting. Ignored when \code{M} is treated as a
#'   covariance/correlation matrix. #preprocessing
#' @param scale_data \code{[FALSE]} A logical value. If \code{TRUE}, scale
#'   data-matrix columns before fitting. Ignored when \code{M} is treated as a
#'   covariance/correlation matrix. #preprocessing
#' @param pm_weights \code{[TRUE]} A logical value. If \code{TRUE}, compute the
#'   leading eigenvectors of the (deflated) covariance matrix with the Spectra
#'   truncated eigensolver. If \code{FALSE}, use a full dense
#'   eigendecomposition. #computation
#' @param eps_pm_weights \code{[1e-4]} Ignored; kept for backward compatibility.
#'   Spectra uses a fixed tolerance of \code{1e-10}. #computation
#' @param maxiter_pm_weights \code{[1000]} Ignored; kept for backward
#'   compatibility. #computation
#' @param pm_varsel \code{[TRUE]} A logical value. If \code{TRUE}, the
#'   generalized eigenproblems inside variable selection are solved with Spectra
#'   for subsets of 25 or more variables and with a dense eigendecomposition for
#'   smaller subsets. If \code{FALSE}, a dense eigendecomposition is always
#'   used. #computation
#' @param eps_pm_varsel \code{[1e-4]} Ignored; kept for backward compatibility.
#'   #computation
#' @param maxiter_pm_varsel \code{[500]} Ignored; kept for backward
#'   compatibility. #computation
#'
#' @details Lists indices and weights_list are paired in selection order (retained entry order for forward-stepwise selection). Backward elimination uses original variable order; fixed supports preserve the supplied order. The weights matrix always uses original variable order.
#'
#' Data matrices are routed to the tall or fat C++ backend. Square
#' matrices are treated as covariance/correlation matrices and use the tall
#' backend.
#'
#' Variable selection is controlled by \code{var_selection}, \code{objective},
#' and \code{intensive}.
#'
#' \tabular{lll}{
#' \code{var_selection} \tab \code{objective} \tab Algorithm \cr
#' \code{"fwd"} \tab \code{"r2"} \tab Forward selection with
#' squared-correlation stopping \cr
#' \code{"bkw"} \tab \code{"r2"} \tab Backward elimination with
#' squared-correlation stopping \cr
#' \code{"step"} \tab \code{"r2"} \tab Forward-stepwise selection with
#' squared-correlation stopping \cr
#' \code{"fwd"} \tab \code{"cvexp"} \tab Forward selection with CVEXP stopping
#' \cr
#' \code{"bkw"} \tab \code{"cvexp"} \tab Backward elimination with CVEXP
#' stopping \cr
#' \code{"step"} \tab \code{"cvexp"} \tab Forward-stepwise selection with
#' CVEXP stopping \cr
#' \code{intensive = TRUE} requires \code{"fwd"} \tab \code{"cvexp"} \tab
#' Intensive forward CVEXP selection \cr
#' }
#'
#' Use \code{fixed_cardinality} to compare methods at equal sparsity or
#' to impose a variable budget. For each component, forward selection stops
#' after selecting the requested number of variables instead of stopping
#' at \code{alpha}. The algorithm still chooses the variables. To specify
#' which variables to use, supply \code{fixed_index_list} instead.
#'
#' Fixed cardinalities require \code{var_selection = "fwd"}. Both backends
#' rank candidates by the squared-correlation criterion. A component
#' cannot have both fixed indices
#' and a fixed cardinality. The upper limit is the number of variables
#' for the tall backend and \eqn{n-1} for the fat backend. For uSPCA,
#' component \eqn{j} requires at least \eqn{j} variables.
#'
#' The fat backend supports only non-intensive forward selection.
#' Candidates are ranked by the increase in regression \eqn{R^2}.
#' With adaptive \code{objective = "cvexp"}, cumulative variance is
#' evaluated after adding each selected variable to decide when to stop.
#'
#' If both \code{n_comps} and \code{ncomp_by_cvexp} are supplied,
#' \code{n_comps} takes precedence and automatic stopping by cumulative
#' variance explained is disabled.
#'
#' The returned object is documented in [spca_object].
#' @return An object of class \code{spca}.
#' 
#' @examples
#' data(holzinger)
#' #default
#' ho_cspca = spca(holzinger, n_comps = 4)
#' #uncorrelated components and subsets determined using CVEXP as stopping rule
#' ho_uspca = spca(holzinger, n_comps = 4, method = "uspca", 
#'                 objective = "cvexp")
#' # Select four variables per component, or set a separate budget for each.
#' ho_equal = spca(holzinger, n_comps = 3, fixed_cardinality = 4)
#' ho_sizes = spca(holzinger, n_comps = 3, fixed_cardinality = c(2, 4, 6))
#' #fix indices for components 1 and 3 and select them for component 2
#' ho_fixed = spca(holzinger, n_comps = 3,
#'                 fixed_index_list = list(c(1, 2), NULL, c(2, 4, 6)))
#' 
#' @family spca
#' @export
spca = function(M,
                n_comps = NULL,
                alpha = 0.95,
                ncomp_by_cvexp = NULL,
                method =  c("cspca", "uspca", "pspca"),
                var_selection = c("fwd", "bkw", "step"),
                objective = c("cvexp", "r2"),
                intensive = FALSE,
                fat_matrix = NULL,
                fixed_index_list = NULL,
                fixed_cardinality = NULL,
                align_signs = TRUE,
                center_data = FALSE,
                scale_data = FALSE,
                pm_weights = TRUE,
                eps_pm_weights = 1e-4,
                maxiter_pm_weights = 1000,
                pm_varsel = TRUE,
                eps_pm_varsel = 1e-4,
                maxiter_pm_varsel = 500) {
  
  if (!is.logical(align_signs) || length(align_signs) != 1L ||
      !is.null(dim(align_signs)) || is.na(align_signs))
    stop("align_signs must be TRUE or FALSE", call. = FALSE)
  
  if (!is.null(fixed_cardinality)) {
    objective = "r2"
    intensive = FALSE
  }
  
  validate_spca_inputs(M = M,
                       alpha = alpha,
                       n_comps = n_comps,
                       ncomp_by_cvexp = ncomp_by_cvexp,
                       method = method,
                       var_selection = var_selection,
                       objective = objective,
                       intensive = intensive,
                       fat_matrix = fat_matrix,
                       fixed_index_list = fixed_index_list,
                       center_data = center_data,
                       scale_data = scale_data,
                       pm_weights = pm_weights,
                       eps_pm_weights = eps_pm_weights,
                       maxiter_pm_weights = maxiter_pm_weights,
                       pm_varsel = pm_varsel,
                       eps_pm_varsel = eps_pm_varsel,
                       maxiter_pm_varsel = maxiter_pm_varsel,
                       fixed_cardinality = fixed_cardinality)
  
  if (is.data.frame(M))
    M = as.matrix(M)
  
  n = nrow(M)
  p = ncol(M)
  
  var_names = colnames(M)
  if(is.null(var_names)) var_names = paste0("V", seq_len(ncol(M)))
  
  
  method_cpp = tolower(substr(trimws(method[1]), 1, 1))
  
  var_selection = switch(tolower(substr(trimws(var_selection[1]), 1, 1)),
                         "f" = "fwd",
                         "b" = "bkw",
                         "s" = "step")
  objective = switch(tolower(substr(trimws(objective[1]), 1, 1)),
                     "r" = "r2",
                     "c" = "cvexp")
  if (intensive) {
    if (var_selection != "fwd") {
      stop("Intensive variable selection is only implemented for forward
           selection", call. = FALSE)
    }
    if (objective == "r2") {
      stop("Intensive variable selection is not implemented for 
           objective = 'r2'", call. = FALSE)
    }
  }
  
  if (!is.null(fixed_cardinality) && var_selection != "fwd")
    stop("fixed_cardinality requires forward selection", call. = FALSE)
  
  var_selection_cpp = switch(var_selection, 
                             "fwd" = 0,
                             "bkw" = 1,
                             "step" = 2)
  
  objective_cpp = switch(objective,
                         "r2" = 0,
                         "cvexp" = 1)
  k = min(p, n, 5) 
  is_symM = is_symmetric_fast(M)
  
  is_datamatrix_M = TRUE
  if ((n == p) && is_symM)
    is_datamatrix_M = FALSE
  
  if (is.null(fat_matrix)) {
    fat_matrix = (is_datamatrix_M && (n < p))
  }
  
  if (isTRUE(fat_matrix)) {
    if (!is_datamatrix_M) {
      warning("fat_matrix = TRUE ignored because the input is a 
              covariance/correlation matrix; using the tall backend")
      use_fat_backend = FALSE
    } else if (n < p) {
      use_fat_backend = TRUE
    } else {
      warning("fat_matrix = TRUE ignored because the data matrix is not fat;
                using the tall backend")
      use_fat_backend = FALSE
    }
  } else {
    use_fat_backend = FALSE
    if (is_datamatrix_M && (n < p))
      warning("fat_matrix = FALSE forces the tall backend on a fat data matrix; X'X may be singular")
  }
  
  if (use_fat_backend) {
    if(intensive){
      stop("Intensive variable selection not implemented for fat matrices.")
    }
    if (var_selection != "fwd") {
      stop(paste("var_selection", var_selection, "is not implemented for fat matrices"), 
           call. = FALSE)
    }
  }
  
  max_n_comps = if (use_fat_backend) n else p
  
  fixed_n_comps = !is.null(n_comps)
  
  if (is.null(n_comps)){
    if (is.null(ncomp_by_cvexp))
      stop("one of n_comps and ncomp_by_cvexp must have a numeric value")
    if (ncomp_by_cvexp < 1) {
      n_comps = 0L
      ncomps_cpp = max_n_comps
    }
    else {
      n_comps = max_n_comps
      ncomps_cpp = max_n_comps
    }
  } else {
    n_comps = as.integer(n_comps)
    ncomps_cpp = n_comps
    ncomp_by_cvexp = 1
  }
  
  fixed_card_cpp = NULL
  if (!is.null(fixed_cardinality))
    fixed_card_cpp = as.integer(rep_len(fixed_cardinality, ncomps_cpp))
  
  indvec_in = NULL
  cardvec_in = NULL
  
  if (is.factor(fixed_index_list))
    fixed_index_list = fac2list(fixed_index_list)
  
  if (!is.null(fixed_index_list)) {
    if (length(fixed_index_list) > ncomps_cpp) {
      warning("fixed_index_list has more elements than the number of components; extra elements are ignored",
              call. = FALSE)
      fixed_index_list = fixed_index_list[seq_len(ncomps_cpp)]
    }
    
    for (j in seq_along(fixed_index_list)) {
      ind_j = fixed_index_list[[j]]
      if (is.null(ind_j) || length(ind_j) == 0L)
        next
      unique_ind_j = unique(ind_j)
      if (length(unique_ind_j) < length(ind_j)) {
        warning(paste0("duplicate indices removed from fixed_index_list component ", j),
                call. = FALSE)
        fixed_index_list[[j]] = unique_ind_j
      }
    }
    
    indvec_in = as.integer(unlist(fixed_index_list, use.names = FALSE)) - 1L
    cardvec_in = lengths(fixed_index_list)
    
    fixed_components = which(cardvec_in > 0L)
    if ((method_cpp == "u") &&
        any(cardvec_in[fixed_components] < fixed_components))
      stop("for uspca components need cardinality not less than component order")
  }
  if (use_fat_backend && (var_selection_cpp != 0)){
    warning("Only forward variable selection for fat matrices is available.
            Switching to that ", call. = FALSE)
    var_selection_cpp = 0
  }
  if (use_fat_backend && intensive){
    warning("intensive is currently available only for tall matrices", 
            call. = FALSE)
    intensive = FALSE
  }
  if (intensive && (objective_cpp != 1)){
    warning("intensive search requires objective = cvexp. Switching to that.", call. = FALSE)
    objective_cpp = 1
  }
  ##  X = M
  if (is_datamatrix_M) {
    if (any(abs(colMeans(M)) > 1e-4)) {
      warning("Centering column means to zero")
      center_data = TRUE
    }
    if (center_data || scale_data) {
      M = standardize_data(M, center_data, scale_data)
      
    }
    if (n < 2)
      stop("a data matrix needs at least two rows", call. = FALSE)
    # covariance (correlation if scaled) matrix: X'X / (n - 1)
    if(!use_fat_backend)
      S = ata(M) / (n - 1)
  } else
    if(!use_fat_backend){
      S = M
    }
  if (use_fat_backend) {
    # the fat backend works with X X'; passing X / sqrt(n - 1) gives
    # X X' / (n - 1). The scores are rescaled to X a below.
    spout = lsspcaTC(X = M / sqrt(n - 1),
                     ncomps = n_comps,
                     stop_criterion = objective_cpp,
                     exact_cvexp = FALSE,
                     alpha = alpha,
                     ncompbycvexp = ncomp_by_cvexp,
                     method = method_cpp,
                     indvec_in = indvec_in,
                     cardvec_in = cardvec_in,
                     PMPC = pm_weights,
                     PMS = pm_varsel,
                     epsPMPC = eps_pm_weights,
                     epsPMS = eps_pm_varsel,
                     maxiterPMPC = maxiter_pm_weights,
                     maxiterPMS = maxiter_pm_varsel,
                     rank_tol = 0.0,
                     fixed_card_in = fixed_card_cpp)
  } else {
    ## TALL_MATRIX BACKEND    
    selection_method_cpp = var_selection_cpp
    if (intensive)
      selection_method_cpp = 3
    
    spout = lsspcaC(S = S,
                    ncomps = n_comps,
                    selection_method = selection_method_cpp,
                    stop_criterion = objective_cpp,
                    exact_cvexp = FALSE,
                    alpha = alpha,
                    ncompbycvexp = ncomp_by_cvexp,
                    method = method_cpp,
                    indvec_in = indvec_in,
                    cardvec_in = cardvec_in,
                    PMPC = pm_weights,
                    PMS = pm_varsel,
                    epsPMPC = eps_pm_weights,
                    epsPMS = eps_pm_varsel,
                    maxiterPMPC = maxiter_pm_weights,
                    maxiterPMS = maxiter_pm_varsel,
                    rank_tol = 0.0,
                    fixed_card_in = fixed_card_cpp)
  }
  
  if (fixed_n_comps && (spout$ncomps != n_comps))
    warning(paste("the number of components computed is", spout$ncomps))
  
  if (is.null(spout$weights)) {
    stop("backend output does not contain weights", call. = FALSE)
  }
  
  if (is.null(spout$card)) {
    stop("backend output does not contain component cardinalities", call. = FALSE)
  }
  
  if (is.null(spout$ind))
    stop("backend output does not contain selected indices", call. = FALSE)
  
  
  
  ## weights=============
  
  # methods take weights to be a matrix
  if (is.vector(spout$weights))
    spout$weights = matrix(spout$weights, ncol = 1)
  
  # Orient backend results before deriving contributions and tall scores.
  if (align_signs) {
    for (j in which(spout$r < 0)) {
      spout$weights[, j] = -spout$weights[, j]
      if (!is.null(spout$weightlist))
        spout$weightlist[[j]] = -spout$weightlist[[j]]
      if (use_fat_backend)
        spout$scores[, j] = -spout$scores[, j]
      spout$cor_comps[j, ] = -spout$cor_comps[j, ]
      spout$cor_comps[, j] = -spout$cor_comps[, j]
      spout$r[j] = -spout$r[j]
    }
  }
  
  rownames(spout$weights) = var_names
  colnames(spout$weights) = paste0("sPC", 1:spout$ncomps)
  
  #contributions =====================  
  contributions = make_contributions(spout$weights)    
  # spca methods take contributions to be a matrix
  if (is.vector(contributions))
    contributions = matrix(contributions, ncol = 1)
  dimnames(contributions) = dimnames(spout$weights)
  
  
  # Preserve backend selection order and matching weights at the R/C++ boundary.
  weights_list = spout$weightlist
  if(is.null(weights_list)){
    weights_list = lapply(seq_len(spout$ncomps), function(i, A) {
      A[spout$ind[[i]], i]
    }, A = spout$weights)
  }
  names(weights_list) = colnames(contributions)
  names(spout$ind) = colnames(contributions)
  
  for(i in seq_along(weights_list)){
    names(weights_list[[i]]) = var_names[spout$ind[[i]]]
  }
  
  n_comps_input = n_comps
  n_comps = spout$ncomps
  
  ## modifying values from lsspcaC 
  if(is.null(spout$totvar))
    spout$totvar = sum(spout$vexpPC)
  spout$vexp = spout$vexp/spout$totvar
  spout$cvexp = spout$cvexp/spout$totvar
  spout$vexpPC = spout$vexpPC/spout$totvar
  
  vexpPC = spout$vexpPC[1:n_comps]
  rvexp =  spout$vexp/vexpPC[1:n_comps]
  rcvexp = spout$cvexp/cumsum(vexpPC[1:n_comps])
  spc_cor = spout$cor_comps
  dimnames(spc_cor) = list(paste0("sPC", seq_len(spout$ncomps)),
                           paste0("sPC", seq_len(spout$ncomps)))
  
  parameters = list(
    method = ifelse(method_cpp == "c", "cspca", 
                    ifelse(method_cpp == "u", "uspca", "pspca")),
    var_selection = var_selection,
    objective = objective,
    intensive = intensive,
    fat_matrix = use_fat_backend
  )
  
  # OUTPUT =================
  
  out = list(weights = spout$weights,
             contributions = contributions,
             n_comps = spout$ncomps,
             cardinality = spout$card,
             vexp = spout$vexp,
             vexp_pc = spout$vexpPC[1:n_comps],
             cvexp = spout$cvexp,
             rvexp = rvexp,
             rcvexp = rcvexp,
             cor_with_pc = spout$r,
             spc_cor = spc_cor,
             tot_var = spout$totvar,
             weights_list = weights_list,
             indices = spout$ind
  )
  if (use_fat_backend) {
    out$scores = spout$scores * sqrt(n - 1)
    out$parameters = parameters
    #    out$cpp_time_wall = spout$Time_wall
    out$time_wall = sum(spout$Time_wall)
    out$time_colnames = spout$Time_colnames
    out$setup_wall = spout$setup_wall
    out$setup_cpu = spout$setup_cpu
    out$time_unit_raw = spout$time_unit_raw
  } 
  else {
    if ((is_datamatrix_M)) {
      out$scores = make_scores(M, spout$weights[, seq_len(spout$ncomps), 
                                                drop = FALSE])
      colnames(out$scores) = paste0("sPC", seq_len(spout$ncomps))
    }
    else{
      out$scores = NULL
    }
    #out$cpp_time_wall = sum(spout$Time)
    
    out$parameters = parameters
    colnames(spout$Time) = spout$Time_colnames
    out$time = spout$Time
    out$time_vec = spout$timevec
    out$time_comp = spout$timecomp
  }
  if (use_fat_backend) {
    out$cpp_time_wall = sum(spout$Time_wall)
  } else {
    out$cpp_time_wall = spout$Time
  }
  
  out$call = match.call()
  class(out) = c("spca", class(out))
  return(out)
}
