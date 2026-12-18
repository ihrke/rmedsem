# Extractors for models estimated with lavaan (see ?`rmedsem-backends`)

#' Stop for multi-group and multilevel lavaan or blavaan models
#' @param mod a fitted `lavaan` or `blavaan` model
#' @return `NULL` (invisibly)
#' @noRd
check_lavaan_groups <- function(mod){
  if (lavaan::lavInspect(mod, "ngroups") > 1)
    stop("Multi-group models are not supported by rmedsem().", call.=FALSE)
  if (lavaan::lavInspect(mod, "nlevels") > 1)
    stop("Multilevel models are not supported by rmedsem().", call.=FALSE)
  invisible(NULL)
}

#' Variables and regression paths of a lavaan or blavaan model
#' @param mod a fitted `lavaan` or `blavaan` model
#' @param package the name of the package
#' @return see `med_structure()`. Paths fixed by a constraint (`a == 0.5`) have
#'   a free index but a standard error of zero; they are reported as fixed.
#' @noRd
lavaan_structure <- function(mod, package){
  pt <- lavaan::parTable(mod)
  model.rows <- pt$op %in% c("=~", "~", "~~")
  reg <- pt[pt$op == "~", ]
  free <- reg$free > 0
  if (!is.null(reg$se))
    free <- free & !(reg$se %in% 0)
  list(package=package,
       vars=unique(c(pt$lhs[model.rows], pt$rhs[model.rows])),
       paths=data.frame(lhs=reg$lhs, rhs=reg$rhs, free=free,
                        zero=!free & abs(reg$est) < 1e-8),
       indicators=indicator_paths(pt),
       ordered=lavaan::lavNames(mod, "ov.ord"),
       product.scale=if (!lavaan_component_sd()) grep(":", reg$rhs, fixed=TRUE, value=TRUE))
}

#' Whether lavaan can standardize `X:W` with SD(X) * SD(W)
#'
#' Versions without the option `std.ov.interaction` always use the standard
#' deviation of the product.
#' @return logical
#' @noRd
lavaan_component_sd <- function()
  "std.ov.interaction" %in% names(lavaan::lavOptions())

#' Set how lavaan standardizes models with interaction terms `X:W`
#'
#' With `"component"`, lavaan's default, the coefficient of `X:W` is
#' standardized with SD(X) * SD(W), but those of X and W are changed to the
#' effects at the means of W and X. With `"product"`, X and W keep their
#' effects at W = 0 and X = 0, but `X:W` is standardized with its own
#' standard deviation.
#' @param mod a fitted `lavaan` or `blavaan` model
#' @param mode `"component"` or `"product"`
#' @return the model with the option set, whatever it was fitted with
#' @noRd
lavaan_std_mode <- function(mod, mode){
  mod@Options$std.ov.interaction <- mode
  mod
}

#' Whether a lavaan model has regressions on interaction terms `X:W`
#' @param mod a fitted `lavaan` or `blavaan` model
#' @return logical
#' @noRd
has_interaction_terms <- function(mod){
  pt <- lavaan::parTable(mod)
  any(pt$op == "~" & grepl(":", pt$rhs, fixed=TRUE))
}

#' Standardized estimates of a lavaan model
#'
#' The coefficients of `X:W` are standardized with SD(X) * SD(W), those of X
#' and W are the effects at W = 0 and X = 0, as for unstandardized estimates
#' (see `lavaan_std_mode()`).
#' @param mod a fitted `lavaan` model
#' @param paths data frame with columns `lhs` and `rhs`
#' @return a list with elements `tab` (data frame with one row per path),
#'   `vcov` (`NULL` if a path is fixed) and `draws` (the standardized
#'   bootstrap samples with one column per path, or `NULL`)
#' @noRd
lavaan_std_paths <- function(mod, paths){
  free <- lavaan::parTable(mod)$free[path_rows(lavaan::parTable(mod), paths)]
  get <- function(mod) {
    tab <- lavaan::standardizedsolution(mod)
    rows <- path_rows(tab, paths)
    draws <- lavaan_boot_std(tab)
    tab$est <- tab$est.std
    list(tab=as.data.frame(tab)[rows, c("lhs", "rhs", "est", "se", "pvalue")],
         vcov=if (all(free > 0))
           unname(unclass(lavaan::lavInspect(mod, what="vcov.std.all"))[free, free, drop=FALSE]),
         draws=if (!is.null(draws)) unname(draws[, rows, drop=FALSE]))
  }
  if (!has_interaction_terms(mod))
    return(get(mod))
  res <- get(lavaan_std_mode(mod, "product"))
  int <- grepl(":", paths$rhs, fixed=TRUE)
  if (any(int)) {
    comp <- get(lavaan_std_mode(mod, "component"))
    res$tab[int, ] <- comp$tab[int, ]
    if (!is.null(res$draws))
      res$draws[, int] <- comp$draws[, int]
    else if (!is.null(res$vcov))
      res$vcov <- lavaan_std_vcov(mod, paths, int, res$tab$se)
  }
  res
}

#' Covariances of the standardized estimates in models with `X:W`
#'
#' Delta method with a numerical Jacobian. The two standardizations of
#' `lavaan_std_paths()` are functions of the same free parameters, so their
#' covariances cannot be taken from the covariance matrix of either of them
#' if the variances of X and W are estimated (`fixed.x = FALSE`).
#' @param mod a fitted `lavaan` model
#' @param paths data frame with columns `lhs` and `rhs`
#' @param int logical, which of the paths are interaction terms
#' @param se the standard errors of the standardized estimates
#' @return the covariance matrix, with the squares of `se` on the diagonal
#' @noRd
lavaan_std_vcov <- function(mod, paths, int, se){
  theta <- lavaan::lav_model_get_parameters(mod@Model)
  V <- unname(unclass(lavaan::lavInspect(mod, "vcov")))
  std <- function(theta) {
    m <- mod
    m@Model <- lavaan::lav_model_set_parameters(mod@Model, theta)
    m@ParTable$est[m@ParTable$free > 0] <- theta
    est <- function(mode) {
      tab <- lavaan::standardizedsolution(lavaan_std_mode(m, mode), se=FALSE)
      tab$est.std[path_rows(tab, paths)]
    }
    ifelse(int, est("component"), est("product"))
  }
  # steps in proportion to the standard errors, whatever the units
  h <- 1e-3 * sqrt(pmax(diag(V), 0))
  jac <- vapply(seq_along(theta), \(i) {
    if (h[i] == 0)
      return(numeric(nrow(paths)))
    step <- replace(numeric(length(theta)), i, h[i])
    (std(theta + step) - std(theta - step)) / (2 * h[i])
  }, numeric(nrow(paths)))
  stats::cov2cor(jac %*% V %*% t(jac)) * outer(se, se)
}

#' Stop for lavaan models without standard errors
#' @param mod a fitted `lavaan` model
#' @return `NULL` (invisibly)
#' @noRd
check_lavaan_se <- function(mod){
  if (identical(lavaan::lavInspect(mod, "options")$se, "none"))
    stop("rmedsem() needs standard errors; the model was fitted with se = \"none\".",
         call.=FALSE)
  invisible(NULL)
}

#' Stop for lavaan models fitted with `ceq.simple = TRUE` and equality
#' constraints
#'
#' lavaan then has no standardized covariance matrix, and the rows of the
#' unstandardized one do not match the indices of the free parameters.
#' @param mod a fitted `lavaan` model
#' @return `NULL` (invisibly)
#' @noRd
check_lavaan_ceq <- function(mod){
  free <- lavaan::parTable(mod)$free
  if (isTRUE(lavaan::lavInspect(mod, "options")$ceq.simple) && anyDuplicated(free[free > 0]))
    stop("Equality constraints in lavaan models fitted with ceq.simple = TRUE are not ",
         "supported by rmedsem(); fit the model with ceq.simple = FALSE (lavaan's default).",
         call.=FALSE)
  invisible(NULL)
}

#' Positions of the paths among the free parameters of a lavaan model
#' @param pt the parameter table
#' @param paths data frame with columns `lhs` and `rhs`
#' @return integer vector; stops if a path is fixed
#' @noRd
free_index <- function(pt, paths){
  free <- pt$free[path_rows(pt, paths)]
  if (any(free == 0))
    stop(sprintf(paste0("The path(s) %s are fixed in the model. rmedsem() requires the ",
                        "paths X -> M, M -> Y and X -> Y to be freely estimated."),
                 paste(sprintf("'%s ~ %s'", paths$lhs[free == 0], paths$rhs[free == 0]),
                       collapse=", ")), call.=FALSE)
  free
}

#' Standardized bootstrap samples of a lavaan model
#' @param tab the result of `lavaan::standardizedsolution()`; the samples are
#'   an attribute whose name depends on the version of lavaan
#' @return a matrix with one column per row of `tab`, or `NULL`
#' @noRd
lavaan_boot_std <- function(tab){
  draws <- attr(tab, "boot_std")
  if (is.null(draws))
    draws <- attr(tab, "boot.std")
  draws
}

#' @rdname rmedsem-backends
#' @export
med_check.lavaan <- function(mod, ...){
  check_lavaan_groups(mod)
  check_lavaan_se(mod)
  check_lavaan_ceq(mod)
  if (!lavaan::lavInspect(mod, "converged"))
    warning("The lavaan model did not converge; results may not be trustworthy.",
            call.=FALSE)
  invisible(NULL)
}

#' @rdname rmedsem-backends
#' @export
med_structure.lavaan <- function(mod, ...)
  lavaan_structure(mod, "lavaan")

#' @rdname rmedsem-backends
#' @export
med_estimates.lavaan <- function(mod, paths, standardized = TRUE, ...){
  if (standardized) {
    s <- lavaan_std_paths(mod, paths)
    V <- s$vcov
    if (lavaan::lavInspect(mod, "options")$se == "bootstrap" && !is.null(s$draws)) {
      # lavaan's standard errors of the standardized solution are the standard
      # deviations (divisor n) of the standardized bootstrap samples; the
      # covariances are taken from the same samples
      draws <- s$draws[stats::complete.cases(s$draws), , drop=FALSE]
      V <- stats::cov(draws) * (nrow(draws) - 1) / nrow(draws)
    } else {
      free_index(lavaan::parTable(mod), paths) # stops if a path is fixed
    }
    return(estimates_list(s$tab, seq_len(nrow(paths)), V, standardized))
  }
  V <- lavaan::vcov(mod)
  tab <- lavaan::parameterEstimates(mod)
  # rows of the vcov are the free parameters, in the order of pt$free;
  # labels can be shared by several parameters (equality constraints)
  free <- free_index(lavaan::parTable(mod), paths)
  estimates_list(tab, path_rows(tab, paths), V[free, free, drop=FALSE], standardized)
}

#' @rdname rmedsem-backends
#' @export
med_draws.lavaan <- function(mod, paths, standardized = TRUE, ...){
  if (lavaan::lavInspect(mod, "options")$se != "bootstrap")
    return(NULL)
  boot <- lavaan::lavInspect(mod, "boot")
  failed <- attr(boot, "error.idx")
  # inadmissible solutions (e.g. negative variances) are kept by lavaan
  inadmissible <- length(setdiff(attr(boot, "nonadmissible"), failed))
  if (standardized) {
    # the standardized solution of each bootstrap sample (lavaan >= 0.6-13)
    draws <- lavaan_std_paths(mod, paths)$draws
    if (is.null(draws)) {
      warning("The standardized bootstrap samples are not available in this lavaan ",
              "version; the Monte-Carlo test is used instead.", call.=FALSE)
      return(NULL)
    }
  } else {
    pt <- lavaan::parTable(mod)
    draws <- boot
    if (length(failed) > 0)
      draws <- draws[-failed, , drop=FALSE]
    draws <- draws[, free_index(pt, paths), drop=FALSE]
  }
  draws <- draws_matrix(draws, "bootstrap",
                        requested=lavaan::lavInspect(mod, "options")$bootstrap)
  attr(draws, "inadmissible") <- inadmissible
  draws
}

#' @rdname rmedsem-backends
#' @export
med_nobs.lavaan <- function(mod)
  lavaan::nobs(mod)


#' @rdname rmedsem-backends
#' @export
med_check.blavaan <- function(mod, ...){
  if (!requireNamespace("blavaan", quietly = TRUE))
    stop("Package 'blavaan' is required for this model. Please install it.", call.=FALSE)
  check_lavaan_groups(mod)
  if (blavaan::blavInspect(mod, "n.chains") < 2)
    warning("The blavaan model has a single chain; convergence cannot be checked ",
            "with R-hat. Use several chains (n.chains).", call.=FALSE)
  rhat <- blavaan::blavInspect(mod, "rhat")
  if (any(is.na(rhat)))
    warning("R-hat is not available for some parameters of the blavaan model; ",
            "check convergence.", call.=FALSE)
  else if (any(rhat > 1.05))
    warning(sprintf("R-hat > 1.05 for some parameters of the blavaan model (max. %.3f); ",
                    max(rhat)), "check convergence.", call.=FALSE)
  neff <- blavaan::blavInspect(mod, "neff")
  if (any(!is.na(neff) & neff < 100))
    warning(sprintf(paste0("The effective sample size is below 100 for some parameters ",
                           "of the blavaan model (min. %.0f); posterior summaries may be ",
                           "imprecise. Use more samples."), min(neff, na.rm=TRUE)),
            call.=FALSE)
  invisible(NULL)
}

#' @rdname rmedsem-backends
#' @export
med_structure.blavaan <- function(mod, ...)
  lavaan_structure(mod, "blavaan")

#' Priors of the paths of a blavaan model
#' @param mod a `blavaan` model
#' @param paths data frame with columns `lhs` and `rhs`
#' @return a list with elements `beta` (blavaan's default prior of
#'   regression coefficients) and `paths` (named character vector, the prior
#'   of each path as given in the parameter table; the default where none is
#'   given)
#' @noRd
blavaan_priors <- function(mod, paths){
  default <- unname(blavaan::blavInspect(mod, "dp")["beta"])
  pt <- lavaan::parTable(mod)
  pr <- if (is.null(pt$prior)) rep("", nrow(paths)) else pt$prior[path_rows(pt, paths)]
  pr[is.na(pr) | !nzchar(pr)] <- default
  list(beta=default, paths=stats::setNames(pr, sprintf("%s ~ %s", paths$lhs, paths$rhs)))
}

#' @rdname rmedsem-backends
#' @export
med_estimates.blavaan <- function(mod, paths, standardized = TRUE, ...){
  draws <- med_draws(mod, paths)
  list(coef=data.frame(lhs=paths$lhs, rhs=paths$rhs,
                       est=colMeans(draws), se=apply(draws, 2, stats::sd),
                       pvalue=pmin(colMeans(draws > 0), colMeans(draws < 0))),
       vcov=stats::cov(draws), standardized=TRUE,
       prior=blavaan_priors(mod, paths))
}

#' Standardized posterior draws of a blavaan model
#' @param mod a `blavaan` model
#' @return a matrix with one column per parameter, with interaction terms
#'   standardized as in `lavaan_std_paths()`
#' @noRd
blavaan_std_posterior <- function(mod){
  if (!has_interaction_terms(mod))
    return(blavaan::standardizedposterior(mod))
  draws <- blavaan::standardizedposterior(lavaan_std_mode(mod, "product"))
  comp <- blavaan::standardizedposterior(lavaan_std_mode(mod, "component"))
  int <- grep("~[^~]*:", colnames(draws))
  draws[, int] <- comp[, int]
  draws
}

#' @rdname rmedsem-backends
#' @export
med_prepare.blavaan <- function(mod, ...){
  # the standardized posterior is computed once (it is slow); it is also
  # reused if the user passes a model returned by med_prepare()
  if (is.null(attr(mod, "rmedsem_stdpost")))
    attr(mod, "rmedsem_stdpost") <- blavaan_std_posterior(mod)
  mod
}

#' @rdname rmedsem-backends
#' @export
med_draws.blavaan <- function(mod, paths, standardized = TRUE, ...){
  # always standardized
  draws <- attr(mod, "rmedsem_stdpost")
  if (is.null(draws))
    draws <- blavaan_std_posterior(mod)
  draws_matrix(draws[, sprintf("%s~%s", paths$lhs, paths$rhs), drop=FALSE],
               "posterior")
}
