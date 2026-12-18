# Extractors for models estimated with cSEM (see ?`rmedsem-backends`)

#' @rdname rmedsem-backends
#' @export
med_check.cSEMResults <- function(mod, nbootstrap = 1000, seed = NULL, ...){
  if (!requireNamespace("cSEM", quietly = TRUE))
    stop("Package 'cSEM' is required for this model. Please install it.", call.=FALSE)
  check_csem_args(nbootstrap, seed)
  if (!inherits(mod, "cSEMResults_default"))
    stop("Only single-group, first-order cSEM models (class 'cSEMResults_default') ",
         "are supported by rmedsem().", call.=FALSE)
  # cSEM::verify() is TRUE for each problem found
  problems <- unclass(cSEM::verify(mod))
  if (any(problems, na.rm=TRUE))
    warning("The cSEM model did not converge or is inadmissible; see cSEM::verify().",
            call.=FALSE)
  invisible(NULL)
}

#' Check the bootstrap arguments for cSEM
#' @param nbootstrap number of bootstrap samples
#' @param seed `NULL` or the seed
#' @return `NULL` (invisibly)
#' @noRd
check_csem_args <- function(nbootstrap, seed){
  check_count(nbootstrap, "nbootstrap", min=2)
  if (!is.null(seed))
    check_count(seed, "seed", min=0)
  invisible(NULL)
}

#' @rdname rmedsem-backends
#' @export
med_structure.cSEMResults <- function(mod, ...){
  structural <- internal_element(mod, c("Information", "Model", "structural"), "cSEM")
  path.idx <- which(structural == 1, arr.ind = TRUE)
  rhs <- colnames(structural)[path.idx[, 2]]
  # cSEM names interaction terms X.W; rmedsem uses X:W
  int <- !rhs %in% rownames(structural)
  rhs[int] <- gsub(".", ":", rhs[int], fixed=TRUE)
  list(package="cSEM", vars=union(rownames(structural), rhs),
       paths=data.frame(lhs=rownames(structural)[path.idx[, 1]], rhs=rhs))
}

#' Names of paths in cSEM's tables
#' @param paths data frame with columns `lhs` and `rhs` (interaction terms
#'   as X:W)
#' @return character vector, e.g. `"Y ~ X.W"`
#' @noRd
csem_names <- function(paths)
  sprintf("%s ~ %s", paths$lhs, gsub(":", ".", paths$rhs, fixed=TRUE))

#' @rdname rmedsem-backends
#' @param nbootstrap (`cSEMResults`) the number of bootstrap samples
#'   (default 1000)
#' @param seed (`cSEMResults`) `NULL` (default) or a non-negative integer,
#'   the seed for the bootstrap. If `NULL`, the seed is drawn from R's random
#'   number generator, so that results can be reproduced with [set.seed()].
#' @export
med_prepare.cSEMResults <- function(mod, nbootstrap = 1000, seed = NULL, ...){
  check_csem_args(nbootstrap, seed)
  # cSEM re-seeds its RNG if no seed is given, which would make set.seed()
  # ineffective; draw the seed from R's RNG instead
  if (is.null(seed))
    seed <- sample.int(.Machine$integer.max, 1)
  cSEM::resamplecSEMResults(mod, .force = TRUE, .R = nbootstrap,
                            .resample_method = "bootstrap", .seed = seed)
}

#' Bootstrap samples of the path coefficients of a cSEM model
#' @param mod a `cSEMResults` object
#' @param paths data frame with columns `lhs` and `rhs`
#' @param ... passed to `med_prepare()` if `mod` has not been resampled
#' @return matrix, one column per path
#' @noRd
csem_resampled <- function(mod, paths, ...){
  if (!inherits(mod, "cSEMResults_resampled"))
    mod <- med_prepare(mod, ...)
  draws <- internal_element(mod, c("Estimates", "Estimates_resample", "Estimates1",
                                   "Path_estimates", "Resampled"), "cSEM")
  draws[, csem_names(paths), drop=FALSE]
}

#' @rdname rmedsem-backends
#' @export
med_estimates.cSEMResults <- function(mod, paths, standardized = TRUE, ...){
  if (!inherits(mod, "cSEMResults_resampled"))
    mod <- med_prepare(mod, ...)
  tab <- internal_element(cSEM::summarize(mod), c("Estimates", "Path_estimates"), "cSEM")
  rows <- match(csem_names(paths), tab$Name)
  # see https://github.com/FloSchuberth/cSEM/issues/542 for the
  # variance-covariance matrix of the path estimates based on bootstrapping
  list(coef=data.frame(lhs=paths$lhs, rhs=paths$rhs, est=tab$Estimate[rows],
                       se=tab$Std_err[rows], pvalue=tab$p_value[rows]),
       vcov=unname(stats::cov(csem_resampled(mod, paths))),
       standardized=TRUE)
}

#' @rdname rmedsem-backends
#' @export
med_draws.cSEMResults <- function(mod, paths, standardized = TRUE, ...){
  if (!inherits(mod, "cSEMResults_resampled"))
    mod <- med_prepare(mod, ...)
  # inadmissible bootstrap samples are dropped by cSEM
  runs <- internal_element(mod, c("Information", "Information_resample", "Number_of_runs"),
                           "cSEM", optional=TRUE)
  draws <- csem_resampled(mod, paths)
  draws_matrix(draws, "bootstrap", requested=if (is.null(runs)) nrow(draws) else runs)
}

#' @rdname rmedsem-backends
#' @export
med_nobs.cSEMResults <- function(mod)
  nrow(internal_element(mod, c("Information", "Data"), "cSEM"))
