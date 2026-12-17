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
  if (inherits(mod, "modsem_pi"))
    check_lavaan_groups(modsem::extract_lavaan(mod))
  invisible(NULL)
}

#' @rdname rmedsem-backends
#' @export
med_structure.modsem <- function(mod, ...){
  tab <- modsem_table(mod, standardized=FALSE)
  model.rows <- tab$op %in% c("=~", "~", "~~")
  list(package="modsem",
       vars=unique(c(tab$lhs[model.rows], tab$rhs[model.rows])),
       paths=tab[tab$op == "~", c("lhs", "rhs")])
}

#' @rdname rmedsem-backends
#' @export
med_estimates.modsem <- function(mod, paths, standardized = TRUE, ...){
  tab <- modsem_table(mod, standardized)
  rows <- path_rows(tab, paths)
  names <- mapply(\(l, r) vcov_name(tab, l, r), paths$lhs, paths$rhs)
  V <- get_sub_squaremat(modsem::modsem_vcov(mod), names)
  # modsem only provides the vcov of the unstandardized estimates; keep the
  # correlations and rescale to the standardized standard errors
  if (standardized)
    V <- rescale_vcov(V, rescaled_variances=tab$se[rows]^2)
  estimates_list(tab, rows, V, standardized)
}

#' @rdname rmedsem-backends
#' @export
med_nobs.modsem <- function(mod)
  modsem::modsem_nobs(mod)
