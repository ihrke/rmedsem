# Effects as functions of the path coefficients
#
# The path coefficients are named by their role:
#   a  = X -> M,       b  = M -> Y,       c  = X -> Y (direct effect),
# and, for moderated mediation with moderator W,
#   a3 = X:W -> M,     b3 = M:W -> Y,     c3 = X:W -> Y.

#' Effects of a Mediation Model
#'
#' These functions are the developer interface of the package. They are used by
#' [rmedsem()] and are not needed to run an analysis.
#'
#' An effect is a function of the path coefficients, together with its
#' gradient. Effects are passed to the test functions (see
#' [rmedsem-inference]).
#'
#' @param name a string, the name of the effect
#' @param fun a function of one argument, a list (or data frame) of path
#'   coefficients with elements named by their role (see Details); returns
#'   the effect (a numeric vector with one element per row of a data frame)
#' @param gradient `NULL` or a function of the same argument returning the
#'   named vector of partial derivatives of `fun` (elements for roles not
#'   given are zero). If `NULL`, the gradient is computed numerically.
#'
#' @details
#' The path coefficients are named by their role in the model: `a` (X -> M),
#' `b` (M -> Y) and `c` (X -> Y), and for moderated mediation with moderator
#' W, `a3` (X:W -> M), `b3` (M:W -> Y) and `c3` (X:W -> Y). The built-in
#' effects are
#' \describe{
#'   \item{`indirect`}{a * b}
#'   \item{`direct`}{c}
#'   \item{`total`}{a * b + c}
#'   \item{`index`}{a * b3 + a3 * b + a3 * b3, the change of the
#'     indirect effect if W increases from 0 to 1: with the conditional
#'     indirect effect IE(w) = (a + a3 w)(b + b3 w), this is IE(1) - IE(0).
#'     If only one of the paths a and b is moderated, it is the index of
#'     moderated mediation (Hayes, 2015), the same for every change of W by
#'     one unit. If both are moderated, IE(w) is quadratic in w and the
#'     change depends on the value of W.}
#'   \item{`index.slope`}{a * b3 + a3 * b, the slope of IE(w) at w = 0 (the
#'     same as `index` if only one of a and b is moderated)}
#'   \item{`total.moderation`}{the index plus c3, the corresponding change of
#'     the total effect}
#' }
#'
#' @return `med_effect()` returns an object of class `med_effect`, a list
#'   with elements `name`, `fun` and `gradient`. Its element `fun` accepts a
#'   named numeric vector of path coefficients (returning a single value) or
#'   a matrix with named columns, one row per draw (returning one value per
#'   draw). `med_effects()` returns a named list of the built-in effects.
#'
#' @examples
#' ind <- med_effects()$indirect
#' theta <- c(a = 0.5, b = 0.4, c = 0.2)
#' ind$fun(theta)
#' effect_gradient(ind, theta)
#'
#' # a user-defined effect, e.g. the proportion mediated
#' pm <- med_effect("prop.mediated", function(p) p$a * p$b / (p$a * p$b + p$c))
#' pm$fun(theta)
#' effect_gradient(pm, theta)
#'
#' @name med_effect
#' @export
med_effect <- function(name, fun, gradient = NULL){
  check_string(name, "name")
  if (!is.function(fun))
    stop("'fun' must be a function.", call.=FALSE)
  if (!is.null(gradient) && !is.function(gradient))
    stop("'gradient' must be NULL or a function.", call.=FALSE)
  # the class makes `p$a` match exactly, not also `a3`
  as_args <- function(theta) {
    p <- if (is.matrix(theta)) as.data.frame(theta) else as.list(theta)
    class(p) <- c("med_theta", class(p)[class(p) != "list"])
    p
  }
  structure(list(name=name,
                 fun=function(theta) {
                   value <- fun(as_args(theta))
                   if (length(value) == 0)
                     stop(sprintf(paste0("Effect '%s' has no value: it may use path ",
                                         "coefficients that are missing (available: %s)."),
                                  name, paste(sprintf("'%s'", if (is.matrix(theta)) colnames(theta)
                                                      else names(theta)), collapse=", ")),
                          call.=FALSE)
                   value
                 },
                 gradient=if (!is.null(gradient)) function(theta) gradient(as_args(theta))),
            class="med_effect")
}

#' @rdname med_effect
#' @export
med_effects <- function(){
  list(
    indirect=med_effect("indirect", \(p) p$a * p$b,
                        \(p) c(a=p$b, b=p$a)),
    direct=med_effect("direct", \(p) p$c,
                      \(p) c(c=1)),
    total=med_effect("total", \(p) p$a * p$b + p$c,
                     \(p) c(a=p$b, b=p$a, c=1)),
    index=med_effect("index", \(p) p$a * p$b3 + p$a3 * p$b + p$a3 * p$b3,
                     \(p) c(a=p$b3, b=p$a3, a3=p$b + p$b3, b3=p$a + p$a3)),
    index.slope=med_effect("index.slope", \(p) p$a * p$b3 + p$a3 * p$b,
                           \(p) c(a=p$b3, b=p$a3, a3=p$b, b3=p$a)),
    total.moderation=med_effect("total.moderation",
                                \(p) p$a * p$b3 + p$a3 * p$b + p$a3 * p$b3 + p$c3,
                                \(p) c(a=p$b3, b=p$a3, a3=p$b + p$b3,
                                       b3=p$a + p$a3, c3=1))
  )
}

#' @rdname med_effect
#' @param effect a `med_effect` object
#' @param theta a named numeric vector of path coefficients
#' @return `effect_gradient()` returns the gradient of `effect` at `theta`, a
#'   numeric vector named like `theta`.
#' @export
effect_gradient <- function(effect, theta){
  grad <- stats::setNames(numeric(length(theta)), names(theta))
  if (is.null(effect$gradient)) {
    # central differences
    for (i in seq_along(theta)) {
      h <- 1e-6 * max(1, abs(theta[[i]]))
      up <- down <- theta
      up[i] <- theta[i] + h
      down[i] <- theta[i] - h
      grad[i] <- (effect$fun(up) - effect$fun(down)) / (2*h)
    }
  } else {
    g <- effect$gradient(theta)
    if (!is.numeric(g) || is.null(names(g)) || any(!nzchar(names(g))))
      stop(sprintf(paste0("The gradient of effect '%s' must return a named numeric vector ",
                          "(names as in the path coefficients, e.g. c(a = ..., b = ...))."),
                   effect$name), call.=FALSE)
    unknown <- setdiff(names(g), names(grad))
    if (length(unknown) > 0)
      stop(sprintf("The gradient of effect '%s' has unknown element(s) %s; the paths are %s.",
                   effect$name, paste(sprintf("'%s'", unknown), collapse=", "),
                   paste(sprintf("'%s'", names(grad)), collapse=", ")), call.=FALSE)
    if (anyDuplicated(names(g)) || any(!is.finite(g)))
      stop(sprintf("The gradient of effect '%s' must have unique names and finite values.",
                   effect$name), call.=FALSE)
    grad[names(g)] <- g
  }
  grad
}

#' Path coefficients by their exact names
#' @param x a list or data frame of path coefficients
#' @param name the role of a path
#' @return the coefficient(s), or `NULL` if there is none with this name
#' @noRd
#' @export
`$.med_theta` <- function(x, name)
  x[[name, exact=TRUE]]

#' @export
print.med_effect <- function(x, ...){
  cat(sprintf("Effect '%s' of the path coefficients\n", x$name))
  invisible(x)
}
