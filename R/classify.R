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


#' Type of Mediation According to Baron and Kenny
#'
#' A p-value is considered significant if it is strictly smaller than the
#' threshold; a p-value equal to the threshold (or `NA`) is not significant.
#' @param res an `rmedsem` object with elements `med.data` and `sobel`
#' @return one of `"none"` (STEP 1 or STEP 2 not significant), `"complete"`
#'   (Sobel significant, STEP 3 not), `"partial"` (all significant),
#'   `"partial_sobel_ns"` (STEP 3 significant, Sobel not) or
#'   `"partial_all_ns"` (neither STEP 3 nor Sobel significant)
#' @noRd
bk_type <- function(res){
  d <- res$med.data
  sig <- function(p) isTRUE(p < d$sig_thresh)
  if (!sig(d$pvals$moi) || !sig(d$pvals$dom))
    return("none")
  sobel.sig <- sig(res$sobel[["pval"]])
  step3.sig <- sig(d$pvals$doi)
  if (sobel.sig && !step3.sig) "complete"
  else if (sobel.sig && step3.sig) "partial"
  else if (step3.sig) "partial_sobel_ns"
  else "partial_all_ns"
}


#' Whether the indirect effect is significant for a method
#'
#' Uses `res$significant` (the interval at level `1 - p.threshold` excludes
#' zero, see `test_significant()`) if present, otherwise the p-value.
#' @param res an `rmedsem` object
#' @param method a method name
#' @return a logical
#' @noRd
indirect_significant <- function(res, method){
  if (!is.null(res$significant) && method %in% names(res$significant))
    isTRUE(res$significant[[method]])
  else
    isTRUE(res[[method]][["pval"]] < res$med.data$sig_thresh)
}


#' Type of Mediation According to Zhao, Lynch & Chen
#'
#' The test of the indirect effect is based on the method returned by
#' `zlc_method()`: it is significant if the interval of that method at level
#' `1 - p.threshold` excludes zero (see `indirect_significant()`). The
#' direct effect is significant if its p-value is strictly smaller than the
#' threshold; a p-value equal to the threshold (or `NA`) is not significant.
#' @param res an `rmedsem` object with element `med.data`
#' @return one of `"indirect-only"`, `"direct-only"`, `"no-effect"`,
#'   `"complementary"` or `"competitive"`
#' @noRd
zlc_type <- function(res){
  d <- res$med.data
  sig <- function(p) isTRUE(p < d$sig_thresh)
  ind.sig <- indirect_significant(res, zlc_method(res))
  dir.sig <- sig(d$pvals$doi)
  if (ind.sig && !dir.sig) "indirect-only"
  else if (!ind.sig && dir.sig) "direct-only"
  else if (!ind.sig && !dir.sig) "no-effect"
  else if (with(d$coefs, moi*dom*doi) > 0) "complementary"
  else "competitive"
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
