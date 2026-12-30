#' Compare Two or More \code{spca} Solutions
#'
#' Plots weights and print summary statistics for two or more \code{spca}
#' objects side by side. For the meaning of each summary statistic, see
#' \code{\link{summary.spca}}. Tables and plots can optionally be returned.
#'
#' @param obj_list A list of two or more \code{spca} objects. #input
#' @param n_comps \code{[NULL]} An integer scalar or \code{NULL}. Number of
#'   components to compare. If \code{NULL}, the minimum number of available
#'   components across objects is used. #components
#' @param contributions \code{[TRUE]} A logical value. If \code{TRUE}, compare
#'   percentage contributions; otherwise, compare weights. #weights
#' @param only_nonzero \code{[TRUE]} A logical value. If \code{TRUE}, only
#'   variables with at least one nonzero weight or contribution are plotted or
#'   printed. #sparsity #weights
#' @param variable_groups \code{[NULL]} Optional variable grouping. Can be a
#'   list of indices, a vector, or a factor with one entry per variable. Used to
#'   draw vertical group-separating lines in the weights plot. #groups
#' @param plot_weights \code{[TRUE]} A logical value. If \code{TRUE}, plot the
#'   weights or contributions. #weights #plot
#' @param plot_type \code{["bars"]} A character vector. Values starting with
#'   \code{"b"} use bars; values starting with \code{"p"} use points. Other
#'   values default to bars. #plot
#' @param methods_names \code{[NULL]} An optional character vector with one
#'   label per object. Explicit labels take precedence. If \code{NULL}, use
#'   \code{names(obj_list)}. Unnamed or missing entries receive positional
#'   labels such as \code{M1} or \code{M2}. These labels appear in the plot and,
#'   when \code{col_short_names = FALSE}, in the table column names. #labels
#' @param x_axis_var_names \code{[FALSE]} A logical value. If \code{TRUE}, show
#'   variable names on the x axis of the weights plot. #labels
#' @param col_grouplines \code{["black"]} A character scalar. Color of the
#'   vertical group lines. #groups #colours
#' @param color_scale \code{["ggplot"]} A character vector. Color palette for
#'   bar plots. Accepted values are \code{"ggplot"}, \code{"cbb"},
#'   \code{"printsafe"}, and \code{"bw"}. #colours
#' @param col_short_names \code{[TRUE]} A logical value. If \code{TRUE}, use
#'   short component names such as \code{C1.M1}; otherwise, use names such as
#'   \code{C1.object_name}. #labels #format
#' @param print_tables \code{[TRUE]} A logical value. If \code{FALSE}, suppress
#'   all table printing. Takes priority over \code{print_weights} and
#'   \code{print_summary}. #output
#' @param print_weights \code{[FALSE]} A logical value. If \code{TRUE}, print
#'   the weights or contributions table. #weights #output
#' @param print_summary \code{[TRUE]} A logical value. If \code{TRUE}, print the
#'   summary statistics table when \code{print_tables = TRUE}. #output
#' @param show_plot \code{[TRUE]} A logical value. If \code{TRUE}, show the
#'   weights or contributions plot. #plot #output
#' @param return_tables \code{[FALSE]} A logical value. If \code{TRUE}, return
#'   the weights or contributions matrix and the raw summary matrix. #output
#' @param return_plot \code{[FALSE]} A logical value. If \code{TRUE}, return the
#'   weights or contributions plot. #plot #output
#'
#' @return Invisibly returns \code{NULL} by default. If
#'   \code{return_tables = TRUE}, returns a list containing the comparison
#'   matrix and summary matrix. If \code{return_plot = TRUE}, the returned
#'   object also includes the weights or contributions plot.
#' @examples
#' data(holzinger)
#' ho_uspca = spca(holzinger, n_comps = 4, method = "u")
#' ho_cspca = spca(holzinger, n_comps = 4, method = "c")
#' compare_spca(list(uSPCA = ho_uspca, cSPCA = ho_cspca),
#'              col_short_names = FALSE)
#'
#' @family spca
#' @export
compare_spca = function(
    obj_list,
    n_comps = NULL,
    contributions = TRUE, 
    only_nonzero = TRUE,
    variable_groups = NULL,
    plot_weights = TRUE,
    plot_type = c("bars", "points"),
    methods_names = NULL,
    x_axis_var_names = FALSE,
    col_grouplines = "black",
    color_scale = c("ggplot", "cbb", "printsafe", "bw"), 
    col_short_names = TRUE,
    print_tables = TRUE,
    print_weights = FALSE,
    print_summary = TRUE,
    show_plot = TRUE,
    return_tables = FALSE,
    return_plot = FALSE) {
  tryCatch({
  ## -------------------------------------------------------P
  ## obj_list two or more spca objects
  ##==============================================================P

  logical_args = list(
    contributions = contributions,
    only_nonzero = only_nonzero,
    plot_weights = plot_weights,
    col_short_names = col_short_names,
    print_weights = print_weights,
    print_summary = print_summary,
    return_tables = return_tables,
    print_tables = print_tables,
    return_plot = return_plot,
    show_plot = show_plot
  )
  logical_ok = vapply(logical_args, is_boolean, logical(1))
  if(!all(logical_ok))
    stop(paste(names(logical_ok)[!logical_ok],
               "must be TRUE or FALSE", collapse = "; "))
  
  if(!is.list(obj_list))
    stop("obj_list must be a list")
  if(length(obj_list) < 2)
    stop("obj_list must contain at least 2 spca objects")
  are_spca = sapply(obj_list, is.spca)
  if(!all(are_spca))
    stop(paste("Object number", which(!are_spca), "is not an spca object"))
    
  are_valid_spca = sapply(obj_list, validate_spca)
  if(!all(are_valid_spca))
    stop(paste("Object number", which(!are_valid_spca), "is not a valid spca object"))


  p = nrow(.get_spca_weights(obj_list[[1]]))
  
# check if spca solutions are compatible
  nrow_all = sapply(obj_list, function(a) nrow(.get_spca_weights(a)))
  if(any(nrow_all != p))
    stop(paste("objects", which(nrow_all != nrow_all[1]) , "was built with a different dataset than the first"))
  

# n_objects is number of spca objects
  n_objects = length(obj_list)
  
  if (is.null(methods_names)) {
    methods_names = names(obj_list)
    if (is.null(methods_names)) methods_names = character(n_objects)
    blank = which(is.na(methods_names) | !nzchar(methods_names))
    if (length(blank)) methods_names[blank] = paste0("M", blank)
  } else {
    if(!is.character(methods_names) || anyNA(methods_names))
      stop("methods_names must be NULL or a character vector without missing values")
    if(length(methods_names) != n_objects)
      stop("methods_names must have one name per spca object")
  }
  
  if(!is.character(plot_type) || length(plot_type) < 1 || anyNA(plot_type))
    stop("plot_type must be a non-missing character vector")
  if(!is.character(color_scale) || length(color_scale) < 1 || anyNA(color_scale))
    stop("color_scale must be a non-missing character vector")
  if(!is.character(col_grouplines) || length(col_grouplines) != 1 || anyNA(col_grouplines))
    stop("col_grouplines must be a non-missing character scalar")
  
# if n_comps not specified sets equal to minimum dim
  max_n_comps = min(sapply(obj_list,function(x) length(x$vexp_pc)))
  if (is.null(n_comps)){
    n_comps = max_n_comps
  }
  else{
    if(!is.numeric(n_comps) || length(n_comps) != 1 || is.na(n_comps))
      stop("n_comps must be NULL or a non-missing numeric scalar")
    if(n_comps < 1 || n_comps > max_n_comps)
      stop(paste("n_comps must be between 1 and", max_n_comps))
    n_comps = as.integer(n_comps)
  }
  
  if (print_tables == FALSE){
    print_weights = FALSE
    print_summary = FALSE
    }
  
## A is list of weights of all objects--------------
  if(contributions)
    A = lapply(obj_list, function(x) x$contributions[, 1:n_comps, drop = FALSE])
  else
    A = lapply(obj_list, function(x) .get_spca_weights(x)[, 1:n_comps, 
                                                          drop = FALSE])
  

# graphic parameters  
  pchlist = c(15:20,7:14)
  
# n_plot is number of weights to plot

  if (isTRUE(plot_weights)){
    n_plot = n_comps
  facets_nrows = ceiling(n_plot/3)
  facets_ncols = ceiling(n_plot/facets_nrows)
  if(grepl("^p", plot_type[1]))
    plot_type = "points"
   else
     if(grepl("^b", plot_type[1]))
       plot_type = "bars"
     else{
      warning(paste("plot_type must be points or bars", plot_type, "was passed
                     .\nset to bars"))
      plot_type = "bars"
   }
  
  }
## plot laodings ==================

# identify nonzero weights 
    if(only_nonzero == TRUE){
      zeros = sapply(A, function(x) apply(x, 1, function(y) any(y != 0)))
      ind_nonzero = apply(zeros, 1, any)
      }    
      
    if (!is.null(rownames(.get_spca_weights(obj_list[[1]]))))
      variables_name = rownames(.get_spca_weights(obj_list[[1]]))
    else 
      variables_name = paste0("V", 1:p)

  if(plot_weights){
#helpers in plot.spca
    color_scale = spca_color_scale(color_scale)
    color_pal = spca_fill_palette(color_scale, pc_weights = NULL)
 
    weights_vec = c(sapply(A, function(L, np) c(L[,1:(np)]),
                      np = n_plot))
    if(!is.null(variable_groups)){
      if (is.list(variable_groups)) variable_groups = list2fac(variable_groups)
      if (is.vector(variable_groups)) variable_groups = vec2fac(variable_groups)
      if(length(variable_groups) != p)
        stop("variable_groups must have one entry per variable")
    }
    
    df = data.frame(
      weights = weights_vec, 
      variable = factor(rep(1:p, n_plot * n_objects), labels = variables_name), 
      method = factor(rep(1:n_objects, each = p * n_plot), 
                      labels = methods_names), 
      Comp = factor(rep(rep(1:n_plot, each = p), n_objects), 
                    labels = paste("sPC", 1:n_plot))
      )
    
    if(only_nonzero){
      df = droplevels(df[rep(ind_nonzero, n_plot*n_objects), ])
      df$weights[df$weights == 0] = NA
    }
      ra = range(na.omit(weights_vec))*(1.05)
      #ra[1] = min(0, ra[1])
      di = diff(ra)/5
      yLabels = seq(ra[1], ra[2], di)
      plab = pretty(yLabels)
      
#plot skeleton      
      pl = ggplot(
        data = df, aes(x = variable, y = weights, label = variable)) + 
        facet_wrap(facets = vars(.data$Comp), nrow = facets_nrows, ncol = facets_ncols, 
                   scales = "free_y") + theme_classic() + 
        ggplot2::theme(
          axis.text.x = element_text(angle = 90, vjust = 0.5, size = 8),
          panel.background = element_rect(fill = NA, colour = "black", 
                                      linewidth = 1, linetype = 1),
          legend.position = "bottom", 
          panel.grid.major.y = element_line(color = "grey85")) + 
        geom_abline(intercept = 0, slope = 0, na.rm = TRUE) +
        ggplot2::xlab("variables") + 
        ggplot2::ylab(ifelse(contributions == TRUE, "contributions", "weights"))
     
      if (plot_type == "points"){
        pl = pl + aes(colour = method, shape = method) + 
          geom_point(size = 2, alpha = 0.75, na.rm = TRUE) 
      
      } 
      else{#plots bars

        pl = pl + aes(fill = method, group = method) + 
          ggplot2::geom_col(position = "dodge", color = 
                     ifelse(color_scale == "printsafe", "black", NA), 
                     na.rm = TRUE
                   )
        
        if((!is.null(color_scale[1])) && (color_scale[1] != "ggplot"))
          pl = pl + scale_fill_manual(values = color_pal) 
        if (!isTRUE(x_axis_var_names)) 
          pl = pl + theme(axis.text.x = element_blank())
      }#end plot_weights   
      
# adds vertical lines to separate groups----------------------      
    if (!is.null(variable_groups)){
      if(only_nonzero)
        variable_groups = droplevels(variable_groups[ind_nonzero])
      groups_table = table(variable_groups)
      cuts = cumsum(groups_table)[-length(groups_table)] + 0.5 
      pl = pl + geom_vline(xintercept = cuts, linewidth = 1,
                           colour = col_grouplines, na.rm = TRUE
                           )
      }#end variable_groups
      
    if (contributions == TRUE){
      pl = pl + scale_y_continuous(
        labels = function(x)  paste0(round(x*100,1),"%")
        ) 
      }
      if(show_plot)
        hw = withCallingHandlers(
          {
            plot(pl)
          },
          warning = function(w) {
            if (grepl("Removed .*", conditionMessage(w))) {
              invokeRestart("muffleWarning")
            }
          }
        )
        
##  end plot was } ==================  #
  }#end plot_weights  
 

#TABLES ===========
##weights_matrix======== 
# weights of each object, grouped by their rank  
  
  weights_matrix = matrix(0, nrow = p, ncol = n_objects *n_comps) 
  if (col_short_names == FALSE)
    col_names = paste(rep(paste0("C",1:n_comps), each = n_objects), 
                  rep(methods_names, times = n_comps), sep = "."
                  )
  else
    col_names = paste(rep(paste0("C",1:n_comps), each = n_objects), 
                  paste0("M", rep(1:n_objects, times = n_comps)), sep = "."
                  ) 
  k = 0
  for (i in 1:n_comps){
    for (j in 1:n_objects){
      k = k + 1
      weights_matrix[,k] = A[[j]][,i]
    }
  } # 
  
  colnames(weights_matrix) = col_names
  rownames(weights_matrix) = variables_name
  
  ## summary table ---------------
  ## sum_list is list of summaries for all objects
  
  which_pca = which(sapply(obj_list, function(x) inherits(x, "pca")))
  
  if (length(which_pca)> 0){
    class(obj_list[[which_pca]]) = class(obj_list[[which_pca]])[-1]
  }
      
  sum_list = lapply(obj_list, summary, print_table = FALSE, return_table = TRUE,
                    cor_with_pc = TRUE) 
  
  if (length(which_pca)> 0){
    class(obj_list[[which_pca]]) = c("pca", class(obj_list[[which_pca]]))
  }
  
  
  sum_matrix = matrix(0, nrow = nrow(sum_list[[1]]), ncol = n_objects *n_comps) 
  
  k = 0
  for (i in 1:n_comps){
    for (j in 1:n_objects){
      k = k +1
      sum_matrix[,k] =  sum_list[[j]][,i]
    }  
    }
  colnames(sum_matrix) = col_names
  rownames(sum_matrix) = rownames(sum_list[[1]])  
  n_summat = nrow(sum_matrix)
  
# table shows absolute correlation
    sum_matrix[n_summat, ] =  abs(sum_matrix[n_summat, ])
  
  rownames(sum_matrix)[n_summat] = "abs_r"

## printing----------------------------  
  if(print_tables == TRUE){
    if (print_weights){
      if (only_nonzero == TRUE)
        which_rows = which(ind_nonzero)
      else
        which_rows = 1:p
        weights_matrix_fmt = 
        format_weights(weights_matrix, cols = 1:(n_comps*n_objects), 
                        namescomp = col_names, contributions = contributions, 
                        rows = which_rows
                        )
      if (contributions == TRUE)
        message("Percentage contributions")
      else
        message("Weights")
      print(weights_matrix_fmt, quote = FALSE)
      writeLines(" ")
    }
    sum_matrix_fmt = format_summaries(sum_matrix, contributions)
    if (print_summary) {
      sum_matrix_fmt = format_summaries(sum_matrix, contributions)
      message("Summary statistics")
      print(sum_matrix_fmt, quote = FALSE, justify = "right")
    }
  }  
    ## out list------------------------  
    if(return_tables){
      out = list(weights = weights_matrix, summary = sum_matrix)
      if(contributions) names(out)[1] = "contributions"
    
      if(return_plot)
        out$weights_plot = pl
      return(out)  
    } else{
      if(return_plot)
        return(pl)
      else
        invisible()
    }
  }, error = function(e) {
    stop(paste("compare_spca:", conditionMessage(e)), call. = FALSE)
  })
}


#' Format the Joint Weights/Contributions Matrix for Printing
#' @noRd
format_weights = function(A, cols, digits = 3, rows, noprint = 1E-03,
                          rtn = FALSE, contributions = FALSE, namescomp = NULL) {
  
  if(is.vector(A)) A = matrix(A, ncol = 1)
  if(!is.matrix(A))
    stop(paste("A must be a matrix or vector, not a", class(A)))
  
  
  if (missing(cols))
    cols = seq_len(ncol(A))
  else if (length(cols) == 1L)
    cols = seq_len(cols)
  
  if (missing(rows))
    rows = seq_len(nrow(A))
  else if (length(rows) == 1L)
    rows = seq_len(rows)
  
  A = as.matrix(A[rows, cols, drop = FALSE])
  
  if (!is.null(namescomp) && length(namescomp) == ncol(A)) {
    colnames(A) = namescomp
  } else {
    if (!is.null(namescomp) && length(namescomp) != ncol(A))
      warning("the length of namescomp is incorrect, automatic names assigned")
    colnames(A) = paste("sPC", seq_len(ncol(A)), sep = "")
  }
  
  if (contributions == TRUE) {
    decimals = max(digits - 2, 0)
    weight_matrix_fmt = format(
      round(A * 100, decimals),
      nsmall = decimals, drop0trailing = FALSE,
      scientific = FALSE, justify = "centre"
    )
  } else {
    weight_matrix_fmt = format(
      round(A, digits),
      nsmall = digits, drop0trailing = FALSE,
      scientific = FALSE, justify = "centre"
    )
  }
  
  nc = nchar(weight_matrix_fmt[1L], type = "c")
  weight_matrix_fmt[abs(A) < noprint] = paste(rep(" ", nc), collapse = "")
  
  weight_matrix_fmt = format(weight_matrix_fmt, justify = "right")
  
  weight_matrix_fmt
}

#' Format the Joint Summary Matrix for Printing
#' @noRd
format_summaries = function(sum_matrix, contributions)
  {
    sum_matrix_fmt = format(sum_matrix, digits = 2, drop0trailing = FALSE, 
                          justify = "right", trim = TRUE, scientific = FALSE)
  
  sum_matrix_fmt["Card",] = format(round(sum_matrix["Card",]), digits = 4,
                                   drop0trailing = FALSE, justify = "right",
                                   trim = TRUE, nsmall = 0
                                   )
  sum_matrix_fmt[c(1:4), ] = 
    format(round(sum_matrix[c(1:4),]*100, 1), digits = 1,  nsmall = 1, 
           justify = "right", drop0trailing = FALSE
           )
  for(i in 1:4) sum_matrix_fmt[i, ] = paste0(sum_matrix_fmt[i, ],"%")
  
  n_summat = nrow(sum_matrix)
    sum_matrix_fmt[n_summat, ] = 
    format(round(sum_matrix[n_summat, ],2), digits = 4, drop0trailing = FALSE,
           justify = "right", nsmall = 2, scientific = FALSE
           )
  sum_matrix_fmt = format(sum_matrix_fmt, justify = "right")
  sum_matrix_fmt
}


