# Extractors for models estimated with plssem (see ?`rmedsem-backends`)

#' @rdname rmedsem-backends
#' @export
med_check.PlsModel <- function(mod, ...){
  if (!requireNamespace("plssem", quietly = TRUE))
    stop("Package 'plssem' is required for this model. Please install it.", call.=FALSE)
  if (isTRUE(mod@info$is.mlm))
    stop("Multilevel models are not supported by rmedsem().", call.=FALSE)
  # standard errors, vcov and bootstrap samples are only available if the
  # model was estimated with bootstrapping
  tab <- as.data.frame(plssem::parameter_estimates(mod))
  if (!NROW(plssem::boot(mod)) || all(is.na(tab$se[tab$op == "~"])))
    stop("The plssem model must be estimated with bootstrapping, ",
         "e.g., pls(..., bootstrap = TRUE).", call.=FALSE)
  if (isFALSE(mod@status$convergence))
    warning("The plssem model did not converge; results may not be trustworthy.",
            call.=FALSE)
  if (isFALSE(mod@status$is.admissible))
    warning("The plssem solution is inadmissible; results may not be trustworthy.",
            call.=FALSE)
  invisible(NULL)
}

#' @rdname rmedsem-backends
#' @export
med_structure.PlsModel <- function(mod, ...){
  tab <- as.data.frame(plssem::parameter_estimates(mod))
  model.rows <- tab$op %in% c("=~", "~", "~~")
  list(package="plssem",
       vars=unique(c(tab$lhs[model.rows], tab$rhs[model.rows])),
       paths=tab[tab$op == "~", c("lhs", "rhs")])
}

#' @rdname rmedsem-backends
#' @export
med_estimates.PlsModel <- function(mod, paths, standardized = TRUE, ...){
  tab <- as.data.frame(plssem::parameter_estimates(mod))
  V <- unclass(plssem::vcov(mod, use.labels = FALSE))
  names <- sprintf("%s~%s", paths$lhs, paths$rhs)
  estimates_list(tab, path_rows(tab, paths), V[names, names, drop=FALSE],
                 standardized=TRUE)
}

#' @rdname rmedsem-backends
#' @export
med_draws.PlsModel <- function(mod, paths, standardized = TRUE, ...){
  # For MC-PLS models (e.g., interaction models with ordinal indicators) with
  # delta-method standard errors (plssem's default, `mc.delta.se = TRUE`), the
  # bootstrap replicates are estimated without the Monte-Carlo correction and
  # are not draws of the reported estimates. No draws are returned then, so
  # that the Monte-Carlo test is used.
  if (isTRUE(plssem::is_mcpls(mod)) && isTRUE(mod@info$mc.args$delta.se))
    return(NULL)
  draws <- unclass(plssem::boot(mod))
  # failed or dropped bootstrap replicates are NA
  draws_matrix(draws[, sprintf("%s~%s", paths$lhs, paths$rhs), drop=FALSE],
               "bootstrap")
}

#' @rdname rmedsem-backends
#' @export
med_nobs.PlsModel <- function(mod){
  N <- mod@info$n
  if (is.null(N)) nrow(mod@data) else N
}
