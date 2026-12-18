#' Backends: Extractor Functions for Fitted Models
#'
#' These functions are the developer interface of the package. They are used by
#' [rmedsem()] and are not needed to run an analysis.
#'
#' [rmedsem()] works with any fitted model for which the extractor generics
#' below have methods. These methods are the only code that is specific to an
#' estimation package; all effects, tests, classifications and effect sizes
#' are computed from their output. Methods are provided for `lavaan`,
#' `blavaan`, `cSEMResults` (\pkg{cSEM}), `PlsModel` (\pkg{plssem}) and
#' `modsem` objects. Support for another package is added by writing methods
#' for its model class; see `vignette("extending", package = "rmedsem")` for
#' a complete example.
#'
#' @section Required methods:
#' \describe{
#'   \item{`med_structure(mod, ...)`}{A list with elements `package` (name of
#'     the estimation package, a string), `vars` (character vector with all
#'     variables in the model) and `paths` (a data frame with columns `lhs`
#'     and `rhs`, one row per regression path `lhs ~ rhs`, and optionally a
#'     logical column `free`, `FALSE` for paths fixed to a value, and a
#'     logical column `zero`, `TRUE` for paths fixed to zero, which are then
#'     not followed when the model is searched for other paths from X to Y).
#'     Optional elements are `ordered` (names of ordered categorical variables),
#'     `indicators` (a data frame with columns `lhs` and `rhs`, the paths
#'     from factors, `rhs`, to their indicators, `lhs`, which are followed
#'     in this search) and `product.scale` (names of terms with `:` whose
#'     coefficients are standardized with the standard deviation of the
#'     product). The result is used to
#'     check that the mediation paths exist and to resolve the names of
#'     interaction terms: an interaction of `X` and `W` may be called `X:W`,
#'     `W:X`, `XW` or `WX`. Standardized coefficients of terms with `:` must
#'     be standardized with SD(X) SD(W), unless they are in `product.scale`;
#'     for these and for the other names, [rmedsem()] warns that the standard
#'     deviation of the product is used. Standardized coefficients of X, M and
#'     W must be those at a value of 0 of the variable they interact with, as
#'     for unstandardized coefficients.}
#'   \item{`med_estimates(mod, paths, standardized = TRUE, ...)`}{The
#'     estimates of the regression paths in `paths` (a data frame with
#'     columns `lhs` and `rhs`). A list with elements
#'     \describe{
#'       \item{`coef`}{a data frame with columns `lhs`, `rhs`, `est`, `se`
#'         and `pvalue`, one row per row of `paths`;}
#'       \item{`vcov`}{the variance-covariance matrix of the estimates, with
#'         rows and columns in the order of `paths`;}
#'       \item{`standardized`}{whether the estimates are standardized. A
#'         backend that can only provide standardized (or only
#'         unstandardized) estimates returns them regardless of the argument
#'         `standardized` and sets this flag accordingly.}
#'       \item{`prior`}{(optional, Bayesian backends) a list with element
#'         `beta`, the prior of the regression coefficients, which is
#'         printed.}
#'     }}
#' }
#'
#' @section Optional methods:
#' \describe{
#'   \item{`med_draws(mod, paths, standardized = TRUE, ...)`}{Bootstrap or
#'     posterior draws of the regression paths in `paths`: a numeric matrix
#'     with one row per draw and one column per row of `paths`, with
#'     `attr(, "type")` set to `"bootstrap"` or `"posterior"`, and
#'     optionally `attr(, "requested")`, the number of requested bootstrap
#'     samples including failed ones (the rows are the usable samples), and
#'     `attr(, "inadmissible")`, the number of rows with inadmissible
#'     solutions. The default
#'     method returns `NULL` (no draws), and the indirect effect is then
#'     tested with the Monte-Carlo method.}
#'   \item{`med_check(mod, ...)`}{Stops (or warns) for models that are not
#'     supported, e.g. multi-group or multilevel models or models that did
#'     not converge. The default does nothing.}
#'   \item{`med_prepare(mod, ...)`}{Returns the model, possibly modified for
#'     the other extractors, e.g. re-estimated with bootstrap samples (as for
#'     `cSEMResults`, which uses the arguments `nbootstrap` and `seed`). The
#'     default returns `mod` unchanged.}
#'   \item{`med_nobs(mod)`}{The number of observations. The default calls
#'     [stats::nobs()] and returns `NULL` if that fails.}
#' }
#' [rmedsem()] calls `med_check()`, `med_structure()`, `med_prepare()`,
#' `med_estimates()` and `med_draws()` in this order. Arguments in `...` of
#' [rmedsem()] are passed on to all of them.
#'
#' @param mod a fitted model
#' @param paths a data frame with columns `lhs` and `rhs`, the regression
#'   paths (`lhs ~ rhs`) for which estimates or draws are requested
#' @param standardized a logical, whether standardized estimates are
#'   requested
#' @param ... further arguments passed from [rmedsem()]
#'
#' @return See the sections above.
#'
#' @seealso [rmedsem()], [rmedsem-inference] for tests of the effects
#'
#' @examples
#' mod <- lavaan::sem("read ~ math\nscience ~ read + math",
#'                    data = rmedsem::hsbdemo)
#' str(med_structure(mod))
#' paths <- data.frame(lhs = c("read", "science"), rhs = c("math", "read"))
#' med_estimates(mod, paths)
#' med_draws(mod, paths)  # NULL: no bootstrap
#' med_nobs(mod)
#'
#' @name rmedsem-backends
NULL

#' @rdname rmedsem-backends
#' @export
med_structure <- function(mod, ...)
  UseMethod("med_structure")

#' @rdname rmedsem-backends
#' @export
med_structure.default <- function(mod, ...){
  stop(sprintf(paste0("rmedsem() does not support objects of class '%s'.\n",
                      "Supported model classes are 'lavaan', 'blavaan', ",
                      "'cSEMResults', 'modsem' and 'PlsModel' (plssem). Other ",
                      "classes can be supported with methods for the extractor ",
                      "functions, see ?`rmedsem-backends`."),
               paste(class(mod), collapse="', '")), call.=FALSE)
}

#' @rdname rmedsem-backends
#' @export
med_estimates <- function(mod, paths, standardized = TRUE, ...)
  UseMethod("med_estimates")

#' @rdname rmedsem-backends
#' @export
med_estimates.default <- function(mod, paths, standardized = TRUE, ...)
  stop(sprintf(paste0("There is no med_estimates() method for objects of class '%s'; ",
                      "see ?`rmedsem-backends`."),
               paste(class(mod), collapse="', '")), call.=FALSE)

#' @rdname rmedsem-backends
#' @export
med_draws <- function(mod, paths, standardized = TRUE, ...)
  UseMethod("med_draws")

#' @rdname rmedsem-backends
#' @export
med_draws.default <- function(mod, paths, standardized = TRUE, ...)
  NULL

#' @rdname rmedsem-backends
#' @export
med_check <- function(mod, ...)
  UseMethod("med_check")

#' @rdname rmedsem-backends
#' @export
med_check.default <- function(mod, ...)
  invisible(NULL)

#' @rdname rmedsem-backends
#' @export
med_prepare <- function(mod, ...)
  UseMethod("med_prepare")

#' @rdname rmedsem-backends
#' @export
med_prepare.default <- function(mod, ...)
  mod

#' @rdname rmedsem-backends
#' @export
med_nobs <- function(mod)
  UseMethod("med_nobs")

#' @rdname rmedsem-backends
#' @export
med_nobs.default <- function(mod)
  tryCatch(stats::nobs(mod), error=function(e) NULL)


#' Estimates table with standard column names
#'
#' Renames the columns used by the backends (`std.error`, `p.value`,
#' `est.std`) to `se`, `pvalue` and `est`, where these are missing.
#' @param tab a parameter table
#' @return `tab` with columns `est`, `se` and `pvalue`
#' @noRd
standardize_columns <- function(tab){
  tab <- as.data.frame(tab)
  lookup <- c(se="std.error", pvalue="p.value", est="est.std")
  for (new in names(lookup))
    if (!new %in% names(tab) && lookup[[new]] %in% names(tab))
      names(tab)[names(tab) == lookup[[new]]] <- new
  tab
}

#' Paths between factors or composites and their indicators
#' @param tab a parameter table with columns `lhs`, `op`, `rhs` and `est`
#' @return a data frame of directed paths in the format of regression paths
#'   (`lhs ~ rhs`): factor -> indicator (`=~`) and indicator -> composite
#'   (`<~`), without loadings fixed at zero
#' @noRd
indicator_paths <- function(tab){
  nonzero <- !(abs(tab$est) < 1e-8 & (is.na(tab$se) | tab$se == 0)) %in% TRUE
  f <- tab$op == "=~" & nonzero
  g <- tab$op == "<~" & nonzero
  data.frame(lhs=c(tab$rhs[f], tab$lhs[g]), rhs=c(tab$lhs[f], tab$rhs[g]))
}

#' Rows of a parameter table for regression paths
#'
#' @param tab a parameter table with columns `lhs`, `op` and `rhs`
#' @param paths a data frame with columns `lhs` and `rhs`
#' @return integer vector, the row of `tab` for each row of `paths`; stops if
#'   a path is missing
#' @noRd
path_rows <- function(tab, paths){
  key <- function(l, r) paste(l, r, sep="\r")
  reg <- which(tab$op == "~")
  tab.keys <- key(tab$lhs[reg], tab$rhs[reg])
  path.keys <- key(paths$lhs, paths$rhs)
  dup <- path.keys %in% tab.keys[duplicated(tab.keys)]
  if (any(dup))
    stop(sprintf(paste0("Regression path(s) %s appear more than once in the model ",
                        "(e.g. in several groups), which rmedsem() does not support."),
                 paste(sprintf("'%s ~ %s'", paths$lhs[dup], paths$rhs[dup]), collapse=", ")),
         call.=FALSE)
  idx <- reg[match(path.keys, tab.keys)]
  if (anyNA(idx))
    stop(sprintf("Regression path(s) %s not found in the model.",
                 paste(sprintf("'%s ~ %s'", paths$lhs[is.na(idx)], paths$rhs[is.na(idx)]),
                       collapse=", ")), call.=FALSE)
  idx
}

#' Estimates in the format returned by med_estimates()
#'
#' @param tab a parameter table with columns `lhs`, `rhs`, `est`, `se` and
#'   `pvalue`
#' @param rows the rows of `tab` for the requested paths
#' @param vcov variance-covariance matrix of the requested paths
#' @param standardized logical
#' @return a list, see `med_estimates()`
#' @noRd
estimates_list <- function(tab, rows, vcov, standardized){
  vcov <- unname(as.matrix(vcov))
  list(coef=data.frame(lhs=tab$lhs[rows], rhs=tab$rhs[rows], est=tab$est[rows],
                       se=tab$se[rows], pvalue=tab$pvalue[rows]),
       vcov=vcov, standardized=standardized)
}

#' Draws in the format returned by med_draws()
#' @param draws matrix of draws, one column per path
#' @param type `"bootstrap"` or `"posterior"`
#' @param requested the number of requested draws (including failed ones)
#' @return `draws` without column names, rows with non-finite values removed,
#'   and attributes `type` and `requested`
#' @noRd
draws_matrix <- function(draws, type, requested=nrow(draws)){
  force(requested)
  draws <- unname(as.matrix(draws))
  draws <- draws[rowSums(!is.finite(draws)) == 0, , drop=FALSE]
  attr(draws, "type") <- type
  attr(draws, "requested") <- max(requested, nrow(draws))
  draws
}
