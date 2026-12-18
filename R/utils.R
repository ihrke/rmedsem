# Internal helpers: argument checks, model checks and name resolution

#' Validate common rmedsem arguments
#' @noRd
validate_rmedsem_args <- function(indep, med, dep, approach, p.threshold, effect.size) {
  check_string(indep, "indep")
  check_string(med, "med")
  check_string(dep, "dep")
  if (anyDuplicated(c(indep, med, dep)))
    stop("'indep', 'med' and 'dep' must be three different variables.", call.=FALSE)
  if (!is.numeric(p.threshold) || length(p.threshold) != 1 || is.na(p.threshold) ||
      p.threshold <= 0 || p.threshold >= 1)
    stop("'p.threshold' must be a single number between 0 and 1.", call.=FALSE)
  if (1 - p.threshold == 1)
    stop("'p.threshold' is too small.", call.=FALSE)
  if (!is.character(approach) || length(approach) == 0 ||
      !all(approach %in% c("bk", "zlc")))
    stop("'approach' must be one or more of 'bk', 'zlc'.", call.=FALSE)
  if (!is.null(effect.size) &&
      (!is.character(effect.size) || !all(effect.size %in% c("RIT", "RID", "upsilon"))))
    stop("'effect.size' must be NULL or one or more of 'RIT', 'RID', 'upsilon'.", call.=FALSE)
}

#' Argument checks
#'
#' Small helpers that stop with an informative message if an argument is not
#' of the expected form.
#' @param x the argument value
#' @param name the argument name used in the error message
#' @param min smallest allowed value
#' @return `x` (invisibly)
#' @noRd
check_string <- function(x, name){
  if (!is.character(x) || length(x) != 1 || is.na(x) || !nzchar(x))
    stop(sprintf("'%s' must be a single, non-empty character string.", name), call.=FALSE)
  invisible(x)
}

#' @rdname check_string
#' @noRd
check_flag <- function(x, name){
  if (!is.logical(x) || length(x) != 1 || is.na(x))
    stop(sprintf("'%s' must be a single logical value (TRUE or FALSE).", name), call.=FALSE)
  invisible(x)
}

#' @rdname check_string
#' @noRd
check_count <- function(x, name, min=1, max=Inf){
  if (!is.numeric(x) || length(x) != 1 || !is.finite(x) || x != round(x) || x < min ||
      x > max)
    stop(if (is.finite(max)) sprintf("'%s' must be a single integer between %d and %d.",
                                     name, min, max)
         else sprintf("'%s' must be a single integer >= %d.", name, min), call.=FALSE)
  invisible(x)
}


#' Warn about arguments in ... that no extractor uses
#'
#' The arguments in `...` of [rmedsem()] are passed to the extractor
#' functions; an argument that none of the extractor methods for the
#' class of `mod` has (e.g. `seed` for a lavaan model) is ignored.
#' @param mod the fitted model
#' @param ... the arguments in `...` of [rmedsem()]; stops if one has no name
#' @return the names of the unused arguments
#' @noRd
check_dots <- function(mod, ...){
  if (...length() == 0)
    return(character(0))
  dots <- names(list(...))
  if (is.null(dots) || any(!nzchar(dots)))
    stop("All further arguments of rmedsem() must be named.", call.=FALSE)
  generics <- c("med_check", "med_structure", "med_prepare", "med_estimates",
                "med_draws", "med_nobs")
  used <- character(0)
  for (g in generics)
    for (cl in c(class(mod), "default")) {
      m <- utils::getS3method(g, cl, optional=TRUE)
      if (!is.null(m)) {
        used <- c(used, names(formals(m)))
        break
      }
    }
  # these are set by rmedsem()
  unused <- setdiff(dots, setdiff(used, c("mod", "paths", "standardized", "...")))
  if (length(unused) > 0)
    warning(sprintf("Argument(s) %s are not used for models of class '%s' and are ignored.",
                    paste(sprintf("'%s'", unused), collapse=", "), class(mod)[1]),
            call.=FALSE)
  unused
}

#' @rdname check_string
#' @noRd
check_ci_level <- function(x, name="ci.two.tailed"){
  if (!is.numeric(x) || length(x) != 1 || is.na(x) || x <= 0 || x >= 1)
    stop(sprintf("'%s' must be a single number between 0 and 1 (e.g., 0.95).", name),
         call.=FALSE)
  invisible(x)
}

#' Number of Monte-Carlo replications
#'
#' @param mcreps `NULL` (for backward compatibility; means 5000) or a positive
#'   integer
#' @return the number of Monte-Carlo samples
#' @noRd
resolve_mcreps <- function(mcreps){
  if (is.null(mcreps))
    return(5000L)
  check_count(mcreps, "mcreps", min=2)
  unname(mcreps)
}

#' Check that the mediation variables and paths exist in a model
#'
#' @param vars character vector with all variable names in the model
#' @param paths data frame with columns `lhs` and `rhs`, one row per
#'   regression path (`lhs ~ rhs`)
#' @param indep,med,dep names of the independent, mediator and dependent
#'   variable
#' @return `NULL` (invisibly); stops with an informative error if a variable
#'   or one of the paths X -> M, M -> Y and X -> Y is missing
#' @noRd
check_mediation_model <- function(vars, paths, indep, med, dep){
  roles <- c(indep=indep, med=med, dep=dep)
  missing.vars <- roles[!roles %in% vars]
  if (length(missing.vars) > 0)
    stop(sprintf("Variable %s not found in the model.\nVariables in the model: %s.",
                 paste(sprintf("'%s' (argument '%s')", missing.vars, names(missing.vars)),
                       collapse=", "),
                 paste(sprintf("'%s'", unique(vars)), collapse=", ")),
         call.=FALSE)

  required <- data.frame(lhs=c(med, dep, dep), rhs=c(indep, med, indep),
                         role=c("X -> M", "M -> Y", "X -> Y"))
  has.path <- mapply(\(l, r) any(paths$lhs == l & paths$rhs == r),
                     required$lhs, required$rhs)
  if (!all(has.path)) {
    miss <- required[!has.path, ]
    stop(sprintf(paste0("The model does not contain the regression path(s) %s.\n",
                        "rmedsem() requires the paths X -> M, M -> Y and X -> Y ",
                        "to be estimated."),
                 paste(sprintf("'%s ~ %s' (%s)", miss$lhs, miss$rhs, miss$role),
                       collapse=", ")),
         call.=FALSE)
  }
  invisible(NULL)
}

#' Name of a regression parameter in a variance-covariance matrix
#'
#' `lavaan` and `modsem` use the parameter label (if any) as row name in
#' `vcov()`, otherwise `lhs~rhs`.
#' @param partable a parameter table with columns `lhs`, `op`, `rhs` and
#'   (optionally) `label`
#' @param lhs,rhs left- and right-hand side of the regression path
#' @return a single string
#' @noRd
vcov_name <- function(partable, lhs, rhs){
  if (!is.null(partable$label)) {
    lab <- partable$label[partable$lhs == lhs & partable$op == "~" & partable$rhs == rhs]
    if (length(lab) == 1 && !is.na(lab) && nzchar(lab))
      return(lab)
  }
  sprintf("%s~%s", lhs, rhs)
}


# Interaction terms and variance-covariance matrices

#' Reverse the order of an interaction term, e.g. "X:W" -> "W:X"
#' @noRd
reverse_intterm <- function(xz) {
  if (length(xz) != 1) stop("xz must be a single string")
  paste0(rev(strsplit(xz, ":")[[1]]), collapse = ":")
}


#' @noRd
str_remove <- function(x, pattern) {
  gsub(pattern=pattern, replacement="", x=x)
}


#' Name of an interaction term, e.g. mod_c("X", "W") -> "X:W"
#' @noRd
mod_c <- function(...) {
  paste(..., sep = ":")
}


#' Name of an interaction term as used in the model
#'
#' An interaction of X and W may be called `X:W`, `W:X` or, e.g. in
#' product-indicator models of \pkg{modsem}, `XW` or `WX`. The names with
#' `:` are preferred; if two names of the same kind are in the model, the
#' term is ambiguous and an error is given.
#' @param x a variable name; names without `:` are returned unchanged
#' @param parTable a data frame with columns `lhs` and `rhs`
#' @param error logical, whether to stop if the term is not found
#' @param return_err value returned if the term is not found and `error` is
#'   `FALSE`
#' @param lhs `NULL` or the outcome(s) whose predictors are searched
#' @return the name of the term in `parTable$rhs`
#' @noRd
get_correct_intterm <- function(x, parTable, error=TRUE, return_err=NULL, lhs=NULL) {
  if (length(x) != 1) stop("x must be a single string")
  else if (is.null(x) || !grepl(":", x)) return(x)

  rhs <- if (is.null(lhs)) parTable$rhs else parTable$rhs[parTable$lhs %in% lhs]

  x_z <- x
  z_x <- reverse_intterm(x_z)
  for (cand in list(unique(c(x_z, z_x)), unique(str_remove(c(x_z, z_x), ":")))) {
    found <- intersect(cand, rhs)
    if (length(found) > 1)
      stop(sprintf("The interaction term '%s' is ambiguous: the model contains %s.", x,
                   paste(sprintf("'%s'", found), collapse=" and ")), call.=FALSE)
    if (length(found) == 1)
      return(found)
  }
  if (error) stop(sprintf("Interaction term '%s' not found in the model.", x), call.=FALSE)
  return_err
}




#' Directed paths from X to Y other than X -> Y and X -> M -> Y
#'
#' If the model has other directed paths from X to Y (e.g. through a second
#' mediator), a * b + c is not the total effect of X on Y.
#' @param paths data frame of regression paths with columns `lhs` (outcome)
#'   and `rhs` (predictor), as returned by `med_structure()`
#' @param indep,med,dep names of X, M and Y
#' @param max largest number of paths that are listed; their number grows
#'   exponentially with the number of mediators
#' @return character vector of the other paths, e.g. `"X -> W -> Y"`, with
#'   attribute `truncated` (`TRUE`) if there are more than `max`
#' @noRd
other_routes <- function(paths, indep, med, dep, max=100){
  # only variables that lead to Y
  keep <- dep
  while (length(new <- setdiff(paths$rhs[paths$lhs %in% keep], keep)) > 0)
    keep <- c(keep, new)
  paths <- paths[paths$lhs %in% keep, ]
  succ <- split(paths$lhs, paths$rhs)
  known <- c(paste(indep, dep, sep=" -> "), paste(indep, med, dep, sep=" -> "))
  routes <- character(0)
  walk <- function(node, visited){
    if (length(routes) > max)
      return(invisible(NULL))
    if (node == dep) {
      routes <<- union(routes, setdiff(paste(visited, collapse=" -> "), known))
      return(invisible(NULL))
    }
    for (nxt in setdiff(succ[[node]], visited))
      walk(nxt, c(visited, nxt))
  }
  walk(indep, indep)
  if (length(routes) > max)
    routes <- structure(routes[seq_len(max)], truncated=TRUE)
  routes
}


#' Stop for feedback loops that change the total effect
#'
#' With a feedback loop between descendants of X (e.g. Y -> M in addition to
#' M -> Y), a * b + c is not the total effect. Loops through X itself are no
#' problem: the effect of setting X to a value does not depend on the paths
#' into X.
#' @param paths data frame of regression paths with columns `lhs` and `rhs`
#' @param indep,dep names of X and Y
#' @return `NULL` (invisibly); stops if there is such a loop
#' @noRd
check_feedback <- function(paths, indep, dep){
  p <- paths[paths$lhs != indep, ]
  # all nodes that can be reached from `from` in one or more steps
  reach <- function(from, to.col, from.col) {
    found <- character(0)
    new <- from
    while (length(new) > 0) {
      new <- setdiff(p[[to.col]][p[[from.col]] %in% new], found)
      found <- c(found, unique(new))
    }
    found
  }
  between <- intersect(reach(indep, "lhs", "rhs"), c(dep, reach(dep, "rhs", "lhs")))
  loop <- between[vapply(between, \(v) v %in% reach(v, "lhs", "rhs"), logical(1))]
  if (length(loop) > 0)
    stop(sprintf(paste0("The model has a feedback loop between %s. Models in which the ",
                        "effect of '%s' on '%s' passes through a feedback loop are not ",
                        "supported by rmedsem(), because the total effect is then not ",
                        "a * b + c."),
                 paste(sprintf("'%s'", loop), collapse=" and "), indep, dep), call.=FALSE)
  invisible(NULL)
}


#' Interaction terms that the reported effects do not take into account
#'
#' Predictors of M that contain X, and predictors of Y that contain X or M, in
#' addition to another variable (`X:Z`, or `XZ` and `ZX` if `Z` is a variable
#' of the model) or as a power (`X:X`).
#' @param paths data frame of regression paths with columns `lhs` and `rhs`
#' @param vars names of all variables in the model
#' @param used terms that are part of the analysis (moderation paths)
#' @param indep,med,dep names of X, M and Y
#' @return a named character vector: names are the terms, values the variables
#'   that must be zero for the reported effects to hold
#' @noRd
ignored_interactions <- function(paths, vars, used, indep, med, dep){
  found <- character(0)
  search <- function(lhs, base) {
    parts <- strsplit(base, ":", fixed=TRUE)[[1]]
    for (term in setdiff(paths$rhs[paths$lhs == lhs], c(used, indep, med, names(found)))) {
      rest <- strsplit(term, ":", fixed=TRUE)[[1]]
      if (length(rest) > 1) {
        if (!all(parts %in% rest))
          next
        rest <- rest[-match(parts, rest)]
      } else {
        rest <- vars[term == paste0(vars, base) | term == paste0(base, vars)]
      }
      if (length(rest) > 0)
        found[[term]] <<- paste(sprintf("'%s'", unique(rest)), collapse=" and ")
    }
  }
  search(med, indep)
  search(dep, indep)
  search(dep, med)
  found
}

#' Warn about interaction terms that are not taken into account
#' @param paths,vars,indep,med,dep see `ignored_interactions()`
#' @param analysed the result of `mediation_paths()`
#' @param moderator `NULL` or the name of the moderator
#' @return `NULL` (invisibly)
#' @noRd
check_ignored_interactions <- function(paths, vars, analysed, indep, med, dep, moderator){
  # X:M has its own warning, see xm_interaction()
  used <- c(analysed$rhs, xm_terms(indep, med))
  ign <- ignored_interactions(paths, vars, used, indep, med, dep)
  if (length(ign) > 0)
    warning(sprintf(paste0("The model has interaction term(s) that are not taken into account: ",
                           "%s. The reported effects hold only where %s is 0%s."),
                    paste(sprintf("'%s'", names(ign)), collapse=", "),
                    paste(unique(ign), collapse=" and "),
                    if (is.null(moderator)) " (see argument 'moderator')" else ""),
            call.=FALSE)
  invisible(NULL)
}

#' Warn if an interaction with the moderator is in the model without the
#' moderator itself
#' @param paths data frame of regression paths with columns `lhs` and `rhs`
#' @param analysed the result of `mediation_paths()`
#' @param moderator the name of the moderator
#' @return `NULL` (invisibly)
#' @noRd
check_moderator_main <- function(paths, analysed, moderator){
  int <- analysed[analysed$role %in% c("a3", "b3", "c3") & analysed$exists, ]
  miss <- setdiff(int$lhs, paths$lhs[paths$rhs == moderator])
  if (length(miss) > 0)
    warning(sprintf(paste0("The model has an interaction with the moderator '%s' on %s, but not ",
                           "the path(s) %s. The moderation effects can then be biased."),
                    moderator, paste(sprintf("'%s'", miss), collapse=" and "),
                    paste(sprintf("'%s ~ %s'", miss, moderator), collapse=", ")),
            call.=FALSE)
  invisible(NULL)
}

#' Names of the other paths from X to Y, for messages
#' @param routes the result of `other_routes()`
#' @param max largest number of paths to name
#' @return a string
#' @noRd
format_routes <- function(routes, max=5){
  txt <- paste(utils::head(routes, max), collapse=", ")
  if (length(routes) > max)
    txt <- sprintf("%s and %s%d more", txt,
                   if (isTRUE(attr(routes, "truncated"))) "more than " else "",
                   length(routes) - max)
  txt
}


#' Possible names of the interaction of X and M
#' @param indep,med names of X and M
#' @return character vector
#' @noRd
xm_terms <- function(indep, med)
  c(mod_c(indep, med), mod_c(med, indep), paste0(indep, med), paste0(med, indep))


#' Interaction terms of X and M on Y in the model
#' @param paths data frame of regression paths with columns `lhs` and `rhs`
#' @param indep,med,dep names of X, M and Y
#' @return character vector, names of the terms
#' @noRd
xm_interaction <- function(paths, indep, med, dep)
  intersect(xm_terms(indep, med), paths$rhs[paths$lhs == dep])


#' Check the arguments of a test function
#'
#' @param est estimates: a list with a named numeric `coef` and a square
#'   `vcov` with one row per element of `coef`
#' @param level interval level
#' @param draws `NULL` or a matrix of draws with a column per element of
#'   `est$coef`
#' @return `est`, with the rows and columns of `vcov` in the order of `coef`;
#'   stops with an informative error
#' @noRd
check_test_args <- function(est, level, draws = NULL){
  check_ci_level(level, "level")
  if (!is.list(est) || !is.numeric(est$coef) || is.null(names(est$coef)) ||
      any(!nzchar(names(est$coef))))
    stop("'est$coef' must be a named numeric vector of path coefficients.", call.=FALSE)
  if (anyNA(est$coef))
    stop("'est$coef' must not contain missing values.", call.=FALSE)
  k <- length(est$coef)
  V <- est$vcov
  if (!is.numeric(V) || !identical(dim(as.matrix(V)), c(k, k)) || anyNA(V))
    stop(sprintf("'est$vcov' must be a numeric %d x %d matrix without missing values.",
                 k, k), call.=FALSE)
  if (!is.null(draws) &&
      (!is.matrix(draws) || !all(names(est$coef) %in% colnames(draws)) || nrow(draws) < 2))
    stop("'draws' must be a matrix with one named column per path coefficient and at ",
         "least two rows.", call.=FALSE)
  est$vcov <- align_vcov(as.matrix(V), names(est$coef))
  est
}

#' Covariance matrix in the order of the path coefficients
#' @param V a covariance matrix
#' @param roles names of the coefficients
#' @return `V` with rows and columns in the order of `roles`. The order is not
#'   changed if `V` has no names or other names than the coefficients (e.g.
#'   `Y~X`); stops if only some of the names agree.
#' @noRd
align_vcov <- function(V, roles){
  for (d in 1:2) {
    n <- dimnames(V)[[d]]
    if (!any(n %in% roles))
      next
    if (!setequal(n, roles) || anyDuplicated(n))
      stop("The row and column names of 'est$vcov' must be the names of 'est$coef'.",
           call.=FALSE)
    V <- if (d == 1) V[roles, , drop=FALSE] else V[, roles, drop=FALSE]
  }
  V
}



#' Save the state of R's random number generator
#' @return a function without arguments that restores the state
#' @noRd
save_rng <- function(){
  env <- globalenv()
  old <- if (exists(".Random.seed", envir=env, inherits=FALSE))
    get(".Random.seed", envir=env, inherits=FALSE)
  function() {
    if (!is.null(old))
      assign(".Random.seed", old, envir=env)
    else if (exists(".Random.seed", envir=env, inherits=FALSE))
      rm(".Random.seed", envir=env)
    invisible(NULL)
  }
}


#' Element of an internal structure of another package's model object
#'
#' For results that a package provides no accessor function for. All access
#' to such structures goes through this function, so that a change in the
#' other package gives a clear error instead of a wrong result.
#' @param x a list or S4 object
#' @param path character vector of nested element or slot names
#' @param package name of the package, for the error message
#' @param optional logical, return `NULL` instead of an error if missing
#' @return the element
#' @noRd
internal_element <- function(x, path, package, optional=FALSE){
  for (el in path) {
    x <- if (isS4(x) && el %in% methods::slotNames(x)) methods::slot(x, el)
         else if (is.list(x)) x[[el]]
    if (is.null(x)) {
      if (optional)
        return(NULL)
      stop(sprintf(paste0("The %s model object has no element '%s'. The installed version ",
                          "of %s (%s) may not be supported by rmedsem."),
                   package, paste(path, collapse="$"), package,
                   utils::packageVersion(package)), call.=FALSE)
    }
  }
  x
}
