# Classification of the type of mediation (Baron & Kenny; Zhao, Lynch & Chen)

#' Estimation method used for the Zhao, Lynch & Chen approach
#'
#' Uses `res$zlc.method` if present, otherwise the default of
#' `resolve_primary()` for the built-in methods in `res$est.methods`.
#' @param res an `rmedsem` object
#' @return a single method name
#' @noRd
zlc_method <- function(res){
  if (!is.null(res$zlc.method))
    return(res$zlc.method)
  default_zlc_method(res$est.methods)
}

#' Default method for the Zhao, Lynch & Chen approach
#' @param methods character vector of method names
#' @return the last user-defined method (a name that is not a built-in
#'   method), else the first of `"bayes"`, `"boot"`, `"montc"`, `"delta"`
#'   and `"sobel"` in `methods`
#' @noRd
default_zlc_method <- function(methods){
  order <- c("bayes", "boot", "montc", "delta", "sobel")
  user <- setdiff(methods, order)
  if (length(user) > 0) user[length(user)] else intersect(order, methods)[1]
}


#' Significance of a p-value
#' @param p a p-value or `NA`
#' @param threshold the threshold
#' @return `TRUE` if `p` is strictly smaller than the threshold, `FALSE` if
#'   not, `NA` if `p` is missing
#' @noRd
p_significant <- function(p, threshold){
  if (is.null(p) || length(p) != 1 || is.na(p)) NA else p < threshold
}


#' Tests used by a classification that are not available
#' @param res an `rmedsem` object
#' @param approach `"bk"` or `"zlc"`
#' @return character vector of descriptions of the tests whose result is
#'   missing (empty if all are available)
#' @noRd
missing_tests <- function(res, approach){
  d <- res$med.data
  thr <- d$sig_thresh
  if (approach == "bk") {
    tests <- list("STEP 1 (X -> M)"=p_significant(d$pvals$moi, thr),
                  "STEP 2 (M -> Y)"=p_significant(d$pvals$dom, thr),
                  "STEP 3 (X -> Y)"=p_significant(d$pvals$doi, thr),
                  "the Sobel test"=p_significant(res$sobel[["pval"]], thr))
  } else {
    tests <- list("the test of the indirect effect"=indirect_significant(res, zlc_method(res)),
                  "STEP 1 (X -> Y)"=p_significant(d$pvals$doi, thr))
  }
  names(tests)[vapply(tests, is.na, logical(1))]
}


#' Type of Mediation According to Baron and Kenny
#'
#' The procedure of Baron and Kenny (1986) as adapted for SEM by Iacobucci
#' et al. (2007): the total effect of X on Y is not required to be
#' significant. A p-value is considered significant if it is strictly
#' smaller than the threshold. If a test needed for the decision is not
#' available (`NA`), the type is `"indeterminate"`.
#' @param res an `rmedsem` object with elements `med.data` and `sobel`
#' @return one of `"none"` (STEP 1 or STEP 2 not significant), `"complete"`
#'   (Sobel significant, STEP 3 not), `"partial"` (all significant),
#'   `"partial_sobel_ns"` (STEP 3 significant, Sobel not),
#'   `"partial_all_ns"` (neither STEP 3 nor Sobel significant) or
#'   `"indeterminate"`
#' @noRd
bk_type <- function(res){
  d <- res$med.data
  thr <- d$sig_thresh
  s1 <- p_significant(d$pvals$moi, thr)
  s2 <- p_significant(d$pvals$dom, thr)
  if (isFALSE(s1) || isFALSE(s2))
    return("none")
  sobel.sig <- p_significant(res$sobel[["pval"]], thr)
  step3.sig <- p_significant(d$pvals$doi, thr)
  if (anyNA(c(s1, s2, sobel.sig, step3.sig)))
    return("indeterminate")
  if (sobel.sig && !step3.sig) "complete"
  else if (sobel.sig && step3.sig) "partial"
  else if (step3.sig) "partial_sobel_ns"
  else "partial_all_ns"
}


#' Whether the indirect effect is significant for a method
#'
#' Uses `res$significant` (the interval at level `1 - p.threshold` excludes
#' zero, see `test_decision()`) if present, otherwise the p-value.
#' @param res an `rmedsem` object
#' @param method a method name
#' @return a logical, `NA` if the test is not available
#' @noRd
indirect_significant <- function(res, method){
  if (!is.null(res$significant) && method %in% names(res$significant))
    as.logical(res$significant[[method]])
  else
    p_significant(res[[method]][["pval"]], res$med.data$sig_thresh)
}


#' Type of Mediation According to Zhao, Lynch & Chen
#'
#' The test of the indirect effect is based on the method returned by
#' `zlc_method()`: it is significant if the interval of that method at level
#' `1 - p.threshold` excludes zero (see `indirect_significant()`). The
#' direct effect is significant if its p-value is strictly smaller than the
#' threshold. If one of the tests is not available, the type is
#' `"indeterminate"`.
#' @param res an `rmedsem` object with element `med.data`
#' @return one of `"indirect-only"`, `"direct-only"`, `"no-effect"`,
#'   `"complementary"`, `"competitive"` or `"indeterminate"`
#' @noRd
zlc_type <- function(res){
  d <- res$med.data
  ind.sig <- indirect_significant(res, zlc_method(res))
  dir.sig <- p_significant(d$pvals$doi, d$sig_thresh)
  if (anyNA(c(ind.sig, dir.sig)))
    "indeterminate"
  else if (ind.sig && !dir.sig) "indirect-only"
  else if (!ind.sig && dir.sig) "direct-only"
  else if (!ind.sig && !dir.sig) "no-effect"
  else {
    # sign of the reported estimate, which a user-defined test may change
    ind <- res[[zlc_method(res)]]
    ind <- if ("coef" %in% names(ind)) ind[["coef"]] else with(d$coefs, moi*dom)
    if (ind * d$coefs$doi > 0) "complementary" else "competitive"
  }
}


#' Classify the Type of Mediation
#'
#' @param res an `rmedsem` object with elements `med.approach`, `med.data`
#'   and the tests in `est.methods`
#' @return a list with elements `bk` (see `bk_type()`) and `zlc` (see
#'   `zlc_type()`); an element is `NULL` if the approach was not requested
#' @noRd
classify <- function(res){
  list(bk=if ("bk" %in% res$med.approach) bk_type(res),
       zlc=if ("zlc" %in% res$med.approach) zlc_type(res))
}


#' Stored or computed classification
#' @param res an `rmedsem` object
#' @return `res$classification` if present, otherwise `classify(res)`
#' @noRd
classification <- function(res){
  if (!is.null(res$classification)) res$classification else classify(res)
}
