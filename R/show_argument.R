#' Show help for function arguments
#'
#' @param fun A package function or a fitted spca, pca or eigvals object. #input
#' @param arg One or more argument names, including individual plot controls. #input
#' @param group One or more group names without the hash, or "show_groups"
#'   for an index. Takes precedence over arg. #groups
#' @param show_default \code{[TRUE]} Show defaults from the function signature
#'   without evaluating them. Set to \code{FALSE} to hide defaults while
#'   retaining any available fitted values. #output
#' @details With no selection, prints the function signature. Fitted objects
#'   use the corresponding fitting function. Saved settings take precedence
#'   over literal values in the recorded call. Expressions are never evaluated.
#' @return Invisible NULL.
#' @examples
#' show_argument(spca)
#' show_argument(spca, "alpha", show_default = FALSE)
#' show_argument(spca, c("alpha", "objective"))
#' show_argument(spca, group = "show_groups")
#' show_argument(spca, group = "sparsity")
#' show_argument(utils::getS3method("plot", "spca"), "color_scale")
#' fit = spca(scale(iris[, 1:4]), n_comps = 2, alpha = 0.9)
#' show_argument(fit, "alpha")
#' @export
show_argument = function(fun, arg = NULL, group = NULL,
                                   show_default = TRUE) {
  UseMethod("show_argument")
}

#' @rdname show_argument
#' @export
show_argument.function = function(fun, arg = NULL, group = NULL,
                                   show_default = TRUE) {
  expr = substitute(fun)
  name = if (is.call(expr) && as.character(expr[[1]])[1] %in% c("::", ":::"))
    as.character(expr[[3]]) else deparse1(expr)
  env = environment(fun)
  if (!is.null(env) && isNamespace(env) &&
      !identical(get0(name, env, inherits = FALSE), fun)) {
    # Resolve local aliases and functions returned by getS3method().
    candidates = ls(env, all.names = TRUE)
    for (id in candidates) {
      if (!bindingIsActive(id, env) &&
          identical(get0(id, env, inherits = FALSE), fun)) {
        name = id
        break
      }
    }
  }
  .argument_help(fun, name, arg, group, show_default)
}

#' @rdname show_argument
#' @export
show_argument.spca = function(fun, arg = NULL, group = NULL,
                                   show_default = TRUE) {
  .argument_help(spca, "spca", arg, group, show_default, fun)
}

#' @rdname show_argument
#' @export
show_argument.pca = function(fun, arg = NULL, group = NULL,
                                   show_default = TRUE) {
  .argument_help(pca, "pca", arg, group, show_default, fun)
}

#' @rdname show_argument
#' @export
show_argument.eigvals = function(fun, arg = NULL, group = NULL,
                                   show_default = TRUE) {
  .argument_help(eigvals, "eigvals", arg, group, show_default, fun)
}

.argument_items = function(fun, name, controls) {
  env = environment(fun)
  if (is.null(env) || !isNamespace(env)) stop("No package documentation for ", name)
  pkg = getNamespaceName(env)
  path = getNamespaceInfo(env, "path")
  # A development namespace may have source Rd files but no installed help.
  man = file.path(path, "man")
  docs = if (dir.exists(man)) {
    lapply(list.files(man, "[.]Rd$", full.names = TRUE), tools::parse_Rd)
  } else tools::Rd_db(pkg)
  tag = function(x) attr(x, "Rd_tag")
  nodes = function(x, key)
    Filter(function(y) identical(tag(y), key), x)
  text = function(x) trimws(paste(unlist(x), collapse = ""))
  items = list()
  for (rd in docs) {
    if (!name %in% vapply(nodes(rd, "\\alias"), text, "")) next
    for (block in nodes(rd, "\\arguments")) {
      for (item in nodes(block, "\\item")) {
        for (a in trimws(strsplit(text(item[[1]]), ",")[[1]]))
          items[[a]] = text(item[[2]])
      }
    }
    # The plot controls are a named list documented in an Rd itemize block.
    if (length(controls)) for (detail in nodes(rd, "\\details")) {
      for (block in nodes(detail, "\\itemize")) {
        data = vapply(block, function(x)
          if (identical(tag(x), "\\item")) "\n@" else
            paste(unlist(x), collapse = ""), "")
        entries = strsplit(paste(data, collapse = ""), "\n@", fixed = TRUE)[[1]]
        for (entry in trimws(entries)) {
          a = sub("\\s.*", "", entry)
          if (a %in% names(controls)) items[[a]] = trimws(substring(entry, nchar(a)+1L))
        }
      }
    }
    break
  }
  if (!length(items)) stop("No argument help found for ", name)
  items
}

.argument_help = function(fun, name, arg, group, show_default, fit = NULL) {
  validate_booleans(show_default = show_default)
  if (is.null(arg) && is.null(group)) {
    if (show_default) print(args(fun)) else
      cat(name, "(", paste(names(formals(fun)), collapse = ", "), ")\n", sep = "")
    cat('Use show_argument(', name,
        ', group = "show_groups") to list argument groups.\n', sep = "")
    return(invisible(NULL))
  }
  if (identical(fun, diagnostic_plot)) fun = diagnostic_plot.pca
  defaults = as.list(formals(fun))
  ctrl = defaults[["controls"]]
  controls = if (is.call(ctrl) && identical(ctrl[[1]], quote(list)))
    as.list(ctrl)[-1] else list()
  defaults = c(defaults, controls)
  items = .argument_items(fun, name, controls)
  pattern = "(?<!\\S)#[a-z][a-z_]*(?=\\s|$)"
  tags = lapply(items, function(x)
    substring(regmatches(x, gregexpr(pattern, x, perl = TRUE))[[1]], 2))
  available = sort(unique(as.character(unlist(tags))))
  if (!is.null(group)) {
    if (identical(group, "show_groups")) {
      if (!length(available)) cat("No groups available.\n")
      for (g in available) {
        members = names(items)[vapply(tags, function(x) g %in% x, TRUE)]
        cat(g, ": ", paste(members, collapse = ", "), "\n", sep = "")
      }
      return(invisible(NULL))
    }
    bad = setdiff(group, available)
    if (!length(group) || length(bad))
      stop("group not available: ", paste(bad, collapse = ", "),
           ". Available groups: ", paste(available, collapse = ", "), call. = FALSE)
    arg = names(items)[vapply(tags, function(x) any(x %in% group), TRUE)]
  }
  if (!is.character(arg) || !length(arg) || any(!arg %in% names(items)))
    stop("Unknown argument for ", name, ": ",
         paste(setdiff(arg, names(items)), collapse = ", "), call. = FALSE)
  for (a in unique(arg)) {
    desc = trimws(gsub(pattern, "", items[[a]], perl = TRUE))
    desc = sub("^\\[[^]]*\\]\\s*", "", desc)
    if (a %in% names(defaults) && identical(defaults[[a]], quote(expr=))) {
      cat(a, if (a == "...") "\n" else "= (required)\n")
    } else if (show_default && a %in% names(defaults)) {
      cat(a, "=", deparse1(defaults[[a]]), "\n")
    } else cat(a, "\n")
    if (!is.null(fit)) {
      params = fit[["parameters"]]
      call = fit[["call"]]
      if (a %in% names(params)) {
        cat("  Value used:", deparse1(params[[a]]), "\n")
      } else if (a == "n_comps" && !is.null(fit[["n_comps"]])) {
        cat("  Components fitted:", fit[["n_comps"]], "\n")
      } else if (is.call(call) && a %in% names(call)) {
        value = call[[a]]
        if (is.null(value) || (is.atomic(value) && length(value) == 1L))
          cat("  Supplied value:", deparse1(value), "\n")
      }
    }
    cat(strwrap(desc, indent = 2, exdent = 2), sep = "\n")
  }
  invisible(NULL)
}
