#' Tests of Effects in Mediation Models
#'
#' These functions are the developer interface of the package. They are used by
#' [rmedsem()] and are not needed to run an analysis.
#'
#' Each function tests an effect (e.g. the indirect effect) from the estimated
#' path coefficients and, where needed, their bootstrap or posterior draws.
#' All functions share the signature `f(effect, est, draws, level, ...)`, so
#' that [rmedsem()] can use them interchangeably (argument `inference`).
#' Further methods are added by writing a function with the same signature
#' and return value, see section 'User-defined methods'.
#'
#' \describe{
#'   \item{`med_test_sobel()`}{First-order delta method without the
#'     covariances of the path coefficients. For the indirect effect a * b,
#'     this is the Sobel test with standard error
#'     sqrt(b^2 var(a) + a^2 var(b)).}
#'   \item{`med_test_delta()`}{Delta method: the standard error is
#'     sqrt(g' V g), where g is the gradient of the effect and V the
#'     variance-covariance matrix of the path coefficients.}
#'   \item{`med_test_montecarlo()`}{Monte-Carlo method: `R` samples of the
#'     path coefficients are drawn from a multivariate normal distribution
#'     with the estimates as mean and their variance-covariance matrix; the
#'     standard error is the standard deviation of the effect in these
#'     samples, and the interval is given by its quantiles (percentile
#'     interval). Draws made beforehand can be passed as `theta`, so that
#'     several effects are computed from the same draws.}
#'   \item{`med_test_bootstrap()`}{Nonparametric bootstrap: as the
#'     Monte-Carlo method, but based on the bootstrap draws of the model.}
#'   \item{`med_test_posterior()`}{Posterior summary based on the posterior
#'     draws of a Bayesian model: the posterior mean and standard deviation
#'     of the effect, the posterior probabilities of a positive (`pvpos`) and
#'     a negative (`pvneg`) effect, the evidence ratios for a positive
#'     (`ERpos`) and a negative (`ERneg`) effect, and an equal-tailed or
#'     highest density (`hdi = TRUE`) credible interval. `pval` is the
#'     smaller of `pvpos` and `pvneg`.}
#' }
#' For all frequentist methods, `coef` is the estimate of the effect, `zval`
#' is `coef / se` and `pval` the two-sided p-value of `zval` under the
#' standard normal distribution. The intervals of the Sobel and delta
#' methods are normal-theory intervals. For the Monte-Carlo and bootstrap
#' methods, `pval` is therefore a normal approximation, which can disagree
#' with the percentile interval when the distribution of the effect is
#' skewed (as for the product a * b). [rmedsem()] does not use `pval` to
#' decide whether an effect is significant, but whether the interval at
#' level `1 - p.threshold` excludes zero; for the Sobel and delta methods,
#' both rules give the same decision.
#'
#' @section User-defined methods:
#' A test function receives
#' \describe{
#'   \item{`effect`}{a [med_effect] object: `effect$fun(theta)` returns the
#'     effect for a named vector of path coefficients, or for a matrix of
#'     draws with named columns; [effect_gradient()] returns its gradient.}
#'   \item{`est`}{a list with elements `coef`, `se` and `pvalue` (named
#'     numeric vectors of the path coefficients, named by their role, see
#'     [med_effect]), `vcov` (their variance-covariance matrix) and
#'     `standardized`.}
#'   \item{`draws`}{`NULL` or a matrix of draws of the path coefficients
#'     with named columns and `attr(, "type")` `"bootstrap"` or
#'     `"posterior"`, as returned by [med_draws()].}
#'   \item{`level`}{the level of the interval.}
#' }
#' It returns a named numeric vector with (at least) elements `coef`, `se`,
#' `pval`, `lower` and `upper`, and optionally `zval` and further elements.
#' It is passed to [rmedsem()] as an element of a named list, e.g.
#' `inference = list("sobel", "delta", qb = my_test)`; see
#' `vignette("extending", package = "rmedsem")` for an example.
#'
#' A test function can describe itself with two optional attributes:
#' `framework`, `"frequentist"` (default) or `"bayesian"`, and `interval`,
#' a short description of its interval (e.g. `"normal"` or `"percentile"`;
#' the built-in methods use `"normal"`, `"percentile"`, `"equal-tailed"`
#' and `"HDI"`). If the primary method (argument `primary` of [rmedsem()])
#' is Bayesian, the type of mediation is not classified; the printed
#' output notes which methods have percentile intervals.
#'
#' By default, the last user-defined method is the primary method; it is
#' used for the Zhao, Lynch & Chen approach, the effect sizes and the
#' total and moderation effects. The interval at level `1 - p.threshold`
#' decides whether the indirect effect is significant.
#'
#' @param effect a [med_effect] object, the effect to test
#' @param est a list with the estimates of the path coefficients, see
#'   section 'User-defined methods'
#' @param draws `NULL` or a matrix of bootstrap or posterior draws of the
#'   path coefficients, see section 'User-defined methods'
#' @param level the level of the interval, a number between 0 and 1
#' @param R the number of Monte-Carlo samples
#' @param theta `NULL` or a matrix of Monte-Carlo draws of the path
#'   coefficients, with one named column per element of `est$coef`; if
#'   given, `R` is ignored
#' @param hdi a logical; if `TRUE`, a highest density interval (requires
#'   the \pkg{HDInterval} package), otherwise an equal-tailed interval
#' @param ... further arguments (unused)
#'
#' @return A named numeric vector with elements `coef`, `se`, `zval`, `pval`,
#'   `lower` and `upper`; `med_test_posterior()` returns in addition `pvpos`,
#'   `pvneg`, `ERpos` and `ERneg`.
#'
#' @seealso [rmedsem()], [med_effect()]
#'
#' @examples
#' est <- list(coef = c(a = 0.5, b = 0.4, c = 0.2),
#'             se = c(a = 0.05, b = 0.06, c = 0.07),
#'             vcov = diag(c(0.05, 0.06, 0.07)^2))
#' ind <- med_effects()$indirect
#' med_test_sobel(ind, est)
#' med_test_delta(ind, est)
#' set.seed(1)
#' med_test_montecarlo(ind, est, R = 1000)
#'
#' @name rmedsem-inference
NULL

#' Normal-theory test
#' @param coef estimate
#' @param se standard error
#' @param level interval level
#' @return named vector `coef, se, zval, pval, lower, upper`
#' @noRd
wald_test <- function(coef, se, level){
  z <- coef/se
  w <- stats::qnorm((1 - level)/2, lower.tail=FALSE)
  c(coef=coef, se=se, zval=z, pval=2*stats::pnorm(-abs(z)),
    lower=coef - w*se, upper=coef + w*se)
}

#' Test based on samples of an effect
#' @param coef estimate
#' @param samples samples of the effect
#' @param level interval level
#' @return named vector `coef, se, zval, pval, lower, upper` with percentile
#'   interval
#' @noRd
sample_test <- function(coef, samples, level){
  se <- stats::sd(samples)
  z <- coef/se
  qs <- unname(stats::quantile(samples, c((1 - level)/2, 1 - (1 - level)/2)))
  c(coef=coef, se=se, zval=z, pval=2*stats::pnorm(-abs(z)),
    lower=qs[1], upper=qs[2])
}

#' Draws of a given type
#' @param draws matrix of draws or `NULL`
#' @param type `"bootstrap"` or `"posterior"`
#' @param method name of the method for the error message
#' @return `draws`; stops if `draws` are not of type `type`
#' @noRd
require_draws <- function(draws, type, method){
  if (is.null(draws) || !identical(attr(draws, "type"), type))
    stop(sprintf("The %s method requires %s draws of the model.", method, type),
         call.=FALSE)
  draws
}

#' @rdname rmedsem-inference
#' @export
med_test_sobel <- function(effect, est, draws = NULL, level = 0.95, ...){
  est <- check_test_args(est, level)
  level <- unname(level)
  g <- effect_gradient(effect, est$coef)
  se <- sqrt(sum(g^2 * diag(as.matrix(est$vcov))))
  wald_test(effect$fun(est$coef), se, level)
}

#' @rdname rmedsem-inference
#' @export
med_test_delta <- function(effect, est, draws = NULL, level = 0.95, ...){
  est <- check_test_args(est, level)
  level <- unname(level)
  g <- effect_gradient(effect, est$coef)
  se <- sqrt(drop(t(g) %*% est$vcov %*% g))
  wald_test(effect$fun(est$coef), se, level)
}

#' @rdname rmedsem-inference
#' @export
med_test_montecarlo <- function(effect, est, draws = NULL, level = 0.95, R = 5000,
                                theta = NULL, ...){
  est <- check_test_args(est, level)
  level <- unname(level)
  if (is.null(theta)) {
    theta <- montecarlo_draws(est, R)
  } else if (!is.matrix(theta) || !all(names(est$coef) %in% colnames(theta)) ||
             nrow(theta) < 2) {
    stop("'theta' must be a matrix with one named column per path coefficient and at ",
         "least two rows.", call.=FALSE)
  }
  sample_test(effect$fun(est$coef), effect$fun(theta), level)
}

#' Monte-Carlo draws of the path coefficients
#' @param est estimates (list with `coef` and `vcov`)
#' @param R number of draws
#' @return matrix with `R` rows and one named column per coefficient
#' @noRd
montecarlo_draws <- function(est, R){
  check_count(R, "R", min=2)
  theta <- mvtnorm::rmvnorm(n=R, mean=est$coef, sigma=est$vcov)
  colnames(theta) <- names(est$coef)
  theta
}

#' @rdname rmedsem-inference
#' @export
med_test_bootstrap <- function(effect, est, draws, level = 0.95, ...){
  draws <- require_draws(draws, "bootstrap", "bootstrap")
  est <- check_test_args(est, level, draws)
  level <- unname(level)
  sample_test(effect$fun(est$coef), effect$fun(draws), level)
}

#' @rdname rmedsem-inference
#' @export
med_test_posterior <- function(effect, est, draws, level = 0.95, hdi = FALSE, ...){
  check_flag(hdi, "hdi")
  draws <- require_draws(draws, "posterior", "posterior")
  est <- check_test_args(est, level, draws)
  level <- unname(level)
  samples <- effect$fun(draws)
  coef <- mean(samples)
  se <- stats::sd(samples)
  pvpos <- mean(samples > 0)
  pvneg <- mean(samples < 0)
  ci <- credible_interval(samples, level, hdi)
  c(coef=coef, se=se, zval=coef/se, pval=min(pvpos, pvneg),
    pvpos=pvpos, pvneg=pvneg, ERpos=pvpos/(1 - pvpos), ERneg=pvneg/(1 - pvneg),
    lower=ci[1], upper=ci[2])
}

#' Credible interval of posterior samples
#' @param x samples
#' @param level interval level
#' @param hdi logical, highest density interval instead of equal-tailed
#' @return numeric vector (lower, upper)
#' @noRd
credible_interval <- function(x, level, hdi){
  if (hdi) {
    if (!requireNamespace("HDInterval", quietly = TRUE))
      stop("Package 'HDInterval' is required for 'hdi = TRUE'. Please install it.",
           call.=FALSE)
    unname(HDInterval::hdi(x, credMass=level)[c("lower", "upper")])
  } else {
    unname(stats::quantile(x, c((1 - level)/2, 1 - (1 - level)/2)))
  }
}


#' Built-in test methods
#'
#' The names are those used in the result object (`res$est.methods`); the
#' long names are accepted as aliases in `inference`.
#' @noRd
builtin_methods <- c(sobel="sobel", delta="delta", montc="montc", montecarlo="montc",
                     boot="boot", bootstrap="boot", bayes="bayes", posterior="bayes")

#' Resolve the inference methods for rmedsem()
#'
#' @param inference `NULL`, a character vector of built-in method names or a
#'   list of built-in method names and (named) test functions
#' @param draws the draws returned by `med_draws()` or `NULL`
#' @param mcreps number of Monte-Carlo samples
#' @param hdi logical, highest density intervals for the posterior method
#' @return a named list of functions `f(effect, est, draws, level)`
#' @noRd
resolve_inference <- function(inference, draws, mcreps, hdi){
  type <- attr(draws, "type")
  if (is.null(inference)) {
    inference <- if (identical(type, "posterior")) "bayes"
                 else c("sobel", "delta", if (identical(type, "bootstrap")) "boot" else "montc")
  }
  if (is.character(inference))
    inference <- as.list(inference)
  if (!is.list(inference) || length(inference) == 0)
    stop("'inference' must be NULL, a character vector or a list.", call.=FALSE)

  nms <- if (is.null(names(inference))) rep("", length(inference)) else names(inference)
  methods <- vector("list", length(inference))
  for (i in seq_along(inference)) {
    m <- inference[[i]]
    if (is.character(m) && length(m) == 1 && m %in% names(builtin_methods)) {
      # built-in methods keep their names
      nms[i] <- builtin_methods[[m]]
      methods[[i]] <- builtin_test(nms[i], mcreps, hdi)
    } else if (is.function(m)) {
      if (!nzchar(nms[i]))
        stop("User-defined test functions in 'inference' must be named, ",
             "e.g. inference = list('sobel', qb = my_test).", call.=FALSE)
      fw <- attr(m, "framework")
      if (is.null(fw)) fw <- "frequentist"
      if (!(is.character(fw) && length(fw) == 1 && fw %in% c("frequentist", "bayesian")))
        stop(sprintf("The attribute 'framework' of the test function '%s' must be %s.",
                     nms[i], "\"frequentist\" or \"bayesian\""), call.=FALSE)
      iv <- attr(m, "interval")
      if (!is.null(iv) && !(is.character(iv) && length(iv) == 1 && !is.na(iv)))
        stop(sprintf("The attribute 'interval' of the test function '%s' must be a string.",
                     nms[i]), call.=FALSE)
      methods[[i]] <- method_properties(m, framework=fw, interval=iv)
    } else {
      stop(sprintf("'inference' must contain names of built-in methods (%s) or functions.",
                   paste(sprintf("'%s'", names(builtin_methods)), collapse=", ")),
           call.=FALSE)
    }
  }
  names(methods) <- nms
  if (anyDuplicated(nms))
    stop("The methods in 'inference' must have different names.", call.=FALSE)
  # user-defined methods are stored under their name in the result: they must
  # not use the name of another element of the result or of a built-in method
  custom <- names(methods)[vapply(inference, is.function, logical(1))]
  clash <- intersect(custom, names(builtin_methods))
  if (length(clash) > 0)
    stop(sprintf("User-defined test functions must not have the names of built-in methods (%s).",
                 paste(sprintf("'%s'", clash), collapse=", ")), call.=FALSE)
  # `$` matches partially: names that start with a field name are reserved, too
  reserved <- custom[vapply(custom, \(nm) any(startsWith(nm, result_fields)), logical(1))]
  if (length(reserved) > 0)
    stop(sprintf("The method names %s are reserved (names of elements of the result).",
                 paste(sprintf("'%s'", reserved), collapse=", ")), call.=FALSE)
  if (anyDuplicated(method_label(names(methods))))
    stop("The methods in 'inference' have the same label in the output (",
         paste(sprintf("'%s'", method_label(names(methods))), collapse=", "), ").",
         call.=FALSE)
  methods
}

#' Names of the elements of an rmedsem result (other than the tests)
#' @noRd
result_fields <- c("package", "standardized", "nobs", "ci.level", "ci.type", "posterior",
                   "vars", "est.methods", "zlc.method", "effect.method", "intervals",
                   "primary", "significant",
                   "other.routes", "xm.interaction", "direct.effect", "total.effect", "med.approach",
                   "med.data", "classification", "moderation", "effect.size", "prior",
                   "nboot", "nboot.requested", "nboot.inadmissible", "mcreps", "ndraws", "seed")


#' Built-in test as a function f(effect, est, draws, level)
#' @param method one of `"sobel"`, `"delta"`, `"montc"`, `"boot"`, `"bayes"`
#' @param mcreps number of Monte-Carlo samples
#' @param hdi logical
#' @return a function
#' @noRd
builtin_test <- function(method, mcreps, hdi){
  f <- switch(method,
    sobel=med_test_sobel,
    delta=med_test_delta,
    montc=local({
      # one set of draws per analysis, reused for all effects (and levels)
      theta <- NULL
      key <- NULL
      function(effect, est, draws, level){
        k <- list(est$coef, est$vcov)
        if (is.null(theta) || !identical(k, key)) {
          theta <<- montecarlo_draws(est, mcreps)
          key <<- k
        }
        med_test_montecarlo(effect, est, draws, level, theta=theta)
      }
    }),
    boot=med_test_bootstrap,
    bayes=function(effect, est, draws, level)
      med_test_posterior(effect, est, draws, level, hdi=hdi))
  method_properties(f, builtin=TRUE,
                    framework=if (method == "bayes") "bayesian" else "frequentist",
                    interval=switch(method, sobel=, delta="normal", montc=, boot="percentile",
                                    bayes=if (hdi) "HDI" else "equal-tailed"))
}


#' Properties of a test method
#'
#' Properties are attributes of a test function: `framework`
#' (`"frequentist"` or `"bayesian"`) and `interval` (a short description of
#' the interval, e.g. `"normal"` or `"percentile"`). For user-defined
#' methods, they are optional (default: frequentist, interval not
#' described).
#' @param f a test function
#' @param builtin logical, whether `f` is a built-in method
#' @param framework,interval the properties
#' @return `f` with the properties as attributes
#' @noRd
method_properties <- function(f, builtin=FALSE, framework="frequentist", interval=NULL){
  attr(f, "builtin") <- builtin
  attr(f, "framework") <- framework
  attr(f, "interval") <- interval
  f
}


#' Primary method of an analysis
#'
#' The primary method is used for the Zhao, Lynch & Chen approach, the total
#' and moderation effects and the effect sizes. By default, it does not
#' depend on the order of the methods: the last user-defined method, else
#' the first of `"bayes"`, `"boot"`, `"montc"`, `"delta"` and `"sobel"`.
#' @param primary `NULL` or the name of a method
#' @param methods named list of test functions (result of
#'   `resolve_inference()`)
#' @return a method name
#' @noRd
resolve_primary <- function(primary, methods){
  if (!is.null(primary)) {
    check_string(primary, "primary")
    if (primary %in% names(builtin_methods))
      primary <- builtin_methods[[primary]]
    if (!primary %in% names(methods))
      stop(sprintf("'primary' must be one of the methods in 'inference' (%s).",
                   paste(sprintf("'%s'", names(methods)), collapse=", ")), call.=FALSE)
    return(primary)
  }
  user <- names(methods)[!vapply(methods, \(f) isTRUE(attr(f, "builtin")), logical(1))]
  if (length(user) > 0)
    return(user[length(user)])
  intersect(c("bayes", "boot", "montc", "delta", "sobel"), names(methods))[1]
}

#' Run a test and check its result
#' @param test a test function
#' @param name the name of the method
#' @param effect,est,draws,level passed to `test`
#' @return the named numeric vector returned by `test`, with `zval` added if
#'   missing
#' @noRd
run_test <- function(test, name, effect, est, draws, level){
  r <- test(effect, est, draws, level)
  required <- c("coef", "se", "pval", "lower", "upper")
  if (!is.numeric(r) || is.null(names(r)) || !all(required %in% names(r)))
    stop(sprintf(paste0("The test method '%s' must return a named numeric vector ",
                        "with elements %s."),
                 name, paste(sprintf("'%s'", required), collapse=", ")), call.=FALSE)
  bad <- function(what)
    stop(sprintf("The test method '%s' returned %s.", name, what), call.=FALSE)
  if (anyDuplicated(names(r)))
    bad("elements with the same name")
  if (!is.finite(r[["coef"]]))
    bad("an estimate ('coef') that is missing or not finite")
  if (isTRUE(r[["se"]] < 0))
    bad("a negative standard error ('se')")
  if (isTRUE(r[["pval"]] < 0 || r[["pval"]] > 1))
    bad("a p-value ('pval') outside [0, 1]")
  if (isTRUE(r[["lower"]] > r[["upper"]]))
    bad("an interval with 'lower' larger than 'upper'")
  if (!"zval" %in% names(r))
    r <- c(r[c("coef", "se")], zval=NA_real_, r[setdiff(names(r), c("coef", "se"))])
  r
}


#' Test of an effect and the decision whether it is significant
#'
#' An effect is significant if the interval of the method at level
#' `1 - p.threshold` excludes zero. For the Sobel and delta methods this is
#' the same as `pval < p.threshold`; for the Monte-Carlo and bootstrap
#' methods it uses the percentile interval, not the normal-approximation
#' p-value. If `level` is `1 - p.threshold`, this is the reported interval.
#' Otherwise, the interval is computed in a second call. User-defined tests
#' may draw random numbers: the second call starts from the same state of the
#' random number generator, so that both intervals use the same draws.
#' @param test a test function
#' @param name the name of the method
#' @param effect,est,draws,level passed to `test`
#' @param p.threshold the significance threshold
#' @return a list with elements `test` (see `run_test()`) and `significant`
#'   (`TRUE`, `FALSE` or `NA`, interval not available)
#' @noRd
test_decision <- function(test, name, effect, est, draws, level, p.threshold){
  same <- abs(level - (1 - p.threshold)) < sqrt(.Machine$double.eps)
  replay <- !same && !isTRUE(attr(test, "builtin"))
  if (replay) {
    # make sure that the generator has a state that can be saved
    if (!exists(".Random.seed", envir=globalenv(), inherits=FALSE))
      stats::runif(1)
    before <- save_rng()
  }
  r <- d <- run_test(test, name, effect, est, draws, level)
  if (!same) {
    if (replay) {
      after <- save_rng()
      before()
    }
    d <- run_test(test, name, effect, est, draws, 1 - p.threshold)
    if (replay)
      after()
  }
  list(test=r, significant=if (anyNA(d[c("lower", "upper")])) NA
                           else d[["lower"]] > 0 || d[["upper"]] < 0)
}
