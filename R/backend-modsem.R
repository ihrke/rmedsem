# Extractors for models estimated with modsem (see ?`rmedsem-backends`)

#' Parameter table of a modsem model
#' @param mod a `modsem` object
#' @param standardized logical
#' @return data frame with columns `lhs`, `op`, `rhs`, `est`, `se`,
#'   `pvalue` and (if present) `label`
#' @noRd
modsem_table <- function(mod, standardized){
  tab <- if (standardized) modsem::standardized_estimates(mod)
         else modsem::parameter_estimates(mod)
  standardize_columns(tab)
}

#' @rdname rmedsem-backends
#' @export
med_check.modsem <- function(mod, ...){
  if (!requireNamespace("modsem", quietly = TRUE))
    stop("Package 'modsem' is required for this model. Please install it.", call.=FALSE)
  tab <- modsem::parameter_estimates(mod)
  if (!is.null(tab$group) && length(unique(tab$group)) > 1)
    stop("Multi-group models are not supported by rmedsem().", call.=FALSE)
  tab <- standardize_columns(tab)
  if (all(is.na(tab$se[tab$op == "~"])))
    stop("rmedsem() needs standard errors; fit the modsem model with calc.se = TRUE.",
         call.=FALSE)
  if (inherits(mod, "modsem_pi")) {
    check_lavaan_groups(modsem::extract_lavaan(mod))
    check_lavaan_se(modsem::extract_lavaan(mod))
    check_lavaan_ceq(modsem::extract_lavaan(mod))
    if (!lavaan::lavInspect(modsem::extract_lavaan(mod), "converged"))
      warning("The modsem model did not converge; results may not be trustworthy.",
              call.=FALSE)
  } else if (isFALSE(mod$convergence)) {
    warning("The modsem model did not converge; results may not be trustworthy.",
            call.=FALSE)
  }
  invisible(NULL)
}

#' @rdname rmedsem-backends
#' @export
med_structure.modsem <- function(mod, ...){
  tab <- modsem_table(mod, standardized=FALSE)
  model.rows <- tab$op %in% c("=~", "~", "~~")
  reg <- tab[tab$op == "~", ]
  # fixed paths have no standard error (NA for LMS/QML, 0 otherwise)
  free <- !is.na(reg$se) & reg$se > 0
  list(package="modsem",
       vars=unique(c(tab$lhs[model.rows], tab$rhs[model.rows])),
       paths=data.frame(lhs=reg$lhs, rhs=reg$rhs, free=free,
                        zero=!free & abs(reg$est) < 1e-8),
       indicators=indicator_paths(tab))
}

#' @rdname rmedsem-backends
#' @export
med_estimates.modsem <- function(mod, paths, standardized = TRUE, ...){
  # product-indicator methods: the model is a lavaan model, whose
  # (standardized) estimates and variance-covariance matrix are those of modsem
  if (inherits(mod, "modsem_pi"))
    return(med_estimates.lavaan(modsem::extract_lavaan(mod), paths, standardized))
  if (!inherits(mod, "modsem_da"))
    stop(sprintf("modsem models of class '%s' are not supported by rmedsem().",
                 class(mod)[1]), call.=FALSE)
  # LMS and QML: standardize_model() gives the standardized estimates and their
  # joint variance-covariance matrix (delta method)
  fit <- if (standardized) modsem::standardize_model(mod) else mod
  tab <- standardize_columns(modsem::parameter_estimates(fit))
  rows <- path_rows(tab, paths)
  # rows of the vcov are named by the label of a parameter, or lhs~rhs
  names <- mapply(\(l, r) vcov_name(tab, l, r), paths$lhs, paths$rhs)
  if (standardized && anyDuplicated(names))
    stop(paste0("Paths with the same label (equality constraints) are not supported for ",
                "standardized estimates of LMS and QML models; use standardized = FALSE ",
                "and effect.size = c(\"RIT\", \"RID\") (Upsilon needs standardized estimates)."),
         call.=FALSE)
  V <- modsem::modsem_vcov(fit, type="all")
  if (!all(names %in% rownames(V)))
    stop(sprintf("The variance-covariance matrix of the modsem model has no entries for %s.",
                 paste(sprintf("'%s'", setdiff(names, rownames(V))), collapse=", ")),
         call.=FALSE)
  estimates_list(tab, rows, V[names, names, drop=FALSE], standardized)
}

#' @rdname rmedsem-backends
#' @export
med_nobs.modsem <- function(mod)
  modsem::modsem_nobs(mod)
