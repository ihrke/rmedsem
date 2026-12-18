#' Human-readable labels for estimation methods
#'
#' Unknown methods (e.g., from third-party backends) are labelled by their
#' name in `res$est.methods`.
#' @param methods character vector of method names
#' @return character vector of labels
#' @noRd
method_label <- function(methods){
  labels <- c(sobel="Sobel", delta="Delta", montc="Monte-Carlo",
              boot="Bootstrap", bayes="Bayes")
  ifelse(methods %in% names(labels), labels[methods], methods)
}


#' Print the Header of an rmedsem Object
#' @param res an `rmedsem` object
#' @return `NULL` (invisibly)
#' @noRd
print_header <- function(res){
  cat(sprintf("%s of indirect effect (%s)\n",
              if (is_bayes(res)) "Posterior summary" else "Significance testing",
              ifelse(res$standardized, "standardized", "unstandardized")))
  cat(sprintf("Model estimated with package '%s'%s\n", res$package,
              if (is.null(res$nobs)) "" else sprintf(" (N = %d)", as.integer(res$nobs))))
  cat(with(res$vars, sprintf("Mediation effect: '%s' -> '%s' -> '%s'\n",
                             indep,med,dep)))
  if (isTRUE(res$moderation$has.moderator))
    cat(sprintf("Moderator: '%s' (indirect, direct and total effects at %s = 0)\n",
                res$moderation$moderator, res$moderation$moderator))
  if (length(res$xm.interaction) > 0)
    cat_wrapped(xm_note(res), 0)
  cat("\n")
  invisible(NULL)
}


#' Note that the effects ignore an interaction of X and M
#' @param res an `rmedsem` or `summary.rmedsem` object
#' @return a string
#' @noRd
xm_note <- function(res)
  sprintf(paste("Note: the model has an interaction of '%s' and '%s' on '%s', which the",
                "effects ignore; a * b + c is not the total effect."),
          res$vars$indep, res$vars$med, res$vars$dep)


#' Label of the stored intervals, e.g. "95% CI"
#' @param res an `rmedsem` or `summary.rmedsem` object
#' @return a string
#' @noRd
ci_label <- function(res){
  ci.level <- if (is.null(res$ci.level)) 0.95 else res$ci.level
  sprintf("%s %s", format_percent(ci.level), ci_type(res))
}


#' Print the numbers of Monte-Carlo, bootstrap and posterior samples
#' @param res an `rmedsem` object
#' @return `NULL` (invisibly)
#' @noRd
print_samples <- function(res){
  parts <- character(0)
  if (!is.null(res$mcreps))
    parts <- c(parts, sprintf("Monte-Carlo %d", as.integer(res$mcreps)))
  if (!is.null(res$nboot)) {
    req <- res$nboot.requested
    inadm <- res$nboot.inadmissible
    info <- c(if (!is.null(req) && req > res$nboot) sprintf("of %d requested", as.integer(req)),
              if (!is.null(inadm) && inadm > 0) sprintf("%d inadmissible", as.integer(inadm)))
    parts <- c(parts, paste0(sprintf("bootstrap %d", as.integer(res$nboot)),
                             if (length(info) > 0) sprintf(" (%s)", paste(info, collapse=", "))))
  }
  if (!is.null(res$ndraws))
    parts <- c(parts, sprintf("posterior %d", as.integer(res$ndraws)))
  if (length(parts) > 0)
    cat(strwrap(sprintf("Samples: %s", paste(parts, collapse=", ")), width=80), sep="\n")
  invisible(NULL)
}


#' Print the Table of Frequentist Indirect-Effect Tests
#'
#' One column per element of `res$est.methods`; each `res[[method]]` must be
#' a numeric vector with elements `coef, se, zval, pval, lower, upper`.
#' @param res an `rmedsem` object
#' @param digits an integer, number of digits to print in table
#' @return `NULL` (invisibly)
#' @noRd
print_freq_table <- function(res, digits=3){
  # one row per quantity; fixed decimal places so that all columns use the
  # same precision
  get <- function(n) vapply(res$est.methods, \(m) unname(res[[m]][[n]]), numeric(1))
  fmt <- function(v) format_estimate(v, digits)
  mat <- rbind(fmt(get("coef")), fmt(get("se")), format_fixed(get("zval"), digits),
               format_p(get("pval"), digits),
               sprintf("[%s, %s]", fmt(get("lower")), fmt(get("upper"))))
  dimnames(mat) <- list(c("Indirect effect", "Std. Err.", "z-value", "p-value", ci_label(res)),
                        method_label(res$est.methods))
  print(mat, quote=FALSE, right=TRUE)
  print_samples(res)
  percentile <- if (is.null(res$intervals)) intersect(res$est.methods, c("montc", "boot"))
                else names(res$intervals)[res$intervals %in% "percentile"]
  # only the p-values of the built-in methods are known to be approximations
  approx <- intersect(percentile, c("montc", "boot"))
  own <- setdiff(percentile, approx)
  join <- function(m) paste(method_label(m), collapse=" and ")
  if (length(approx) > 0)
    cat(strwrap(sprintf(paste("Note: for %s, the p-value is a normal approximation",
                              "and the CI a percentile interval."), join(approx)), width=80),
        sep="\n")
  if (length(own) > 0)
    cat(strwrap(sprintf("Note: for %s, the CI is a percentile interval.", join(own)), width=80),
        sep="\n")
  cat("\n")
  invisible(NULL)
}


#' Print the Table of Bayesian Indirect-Effect Tests
#'
#' One column per element of `res$est.methods`. Quantities that a user-defined
#' method does not return are left empty.
#' @param res an `rmedsem` object with posterior summaries
#' @param digits an integer, number of digits to print in table
#' @return `NULL` (invisibly)
#' @noRd
print_bayes_table <- function(res, digits=3){
  fmt <- function(v) format_estimate(v, digits)
  fmt_prob <- function(v) format_fixed(v, digits)
  # evidence ratios span many orders of magnitude: significant digits
  fmt_er <- function(x) ifelse(is.na(x), "", ifelse(is.infinite(x), "\u221E",
                               formatC(x, format="fg", digits=digits)))
  column <- function(m) {
    b <- res[[m]]
    get <- function(n) if (n %in% names(b)) b[[n]] else NA_real_
    c(fmt(get("coef")), fmt(get("se")), fmt_prob(get("pvpos")), fmt_prob(get("pvneg")),
      fmt_er(get("ERpos")), fmt_er(get("ERneg")),
      sprintf("[%s, %s]", fmt(get("lower")), fmt(get("upper"))))
  }
  mat <- as.data.frame(lapply(res$est.methods, column))
  dimnames(mat) <- list(c("Indirect effect", "Posterior SD", "P(>0)", "P(<0)",
                          "ER+", "ER-", ci_label(res)),
                        method_label(res$est.methods))
  print(mat)
  print_samples(res)
  cat("\n")
  invisible(NULL)
}


#' Type of the stored intervals
#' @param res an `rmedsem` object (or `summary.rmedsem` object)
#' @return `res$ci.type` if present (e.g. `"HDI"`), otherwise `"CI"`
#' @noRd
ci_type <- function(res){
  if (is.null(res$ci.type)) "CI" else res$ci.type
}


#' Format p-values
#'
#' The same formatting is used in all printed output: `digits` decimal
#' places, and p-values below `10^-digits` as e.g. `"<0.001"` (never as 0).
#' @param p numeric vector of p-values
#' @param digits number of decimal places
#' @return character vector; `NA` becomes `"NA"`
#' @noRd
format_p <- function(p, digits=3){
  eps <- 10^-digits
  ifelse(is.na(p), "NA",
         ifelse(p < eps, paste0("<", formatC(eps, format="f", digits=digits)),
                formatC(p, format="f", digits=digits)))
}


#' Format a p-value as "p=..." or "p<..."
#' @param p a p-value
#' @param digits number of decimal places
#' @param sep separator around `=` and `<`, e.g. `" "`
#' @return e.g. `"p=0.048"` or `"p<0.001"`
#' @noRd
format_step_p <- function(p, digits=3, sep=""){
  f <- format_p(p, digits)
  if (startsWith(f, "<")) paste0("p", sep, "<", sep, substring(f, 2))
  else paste0("p", sep, "=", sep, f)
}


#' Print a paragraph, wrapped to 80 characters and indented
#' @param text a string
#' @param indent number of spaces
#' @return `NULL` (invisibly)
#' @noRd
cat_wrapped <- function(text, indent){
  cat(strwrap(text, width=80, indent=indent, exdent=indent), sep="\n")
  invisible(NULL)
}


#' Format numbers with a fixed number of decimal places
#' @param x numeric vector
#' @param digits number of decimal places
#' @return character vector; `NA` becomes `""`
#' @noRd
format_fixed <- function(x, digits){
  ifelse(is.na(x), "", formatC(x, format="f", digits=digits))
}


#' Format estimates
#'
#' As `format_fixed()`, but numbers that would be rounded to zero are given in
#' scientific notation (e.g. effects of variables with large units).
#' @param x numeric vector
#' @param digits number of decimal places
#' @return character vector; `NA` becomes `""`
#' @noRd
format_estimate <- function(x, digits){
  small <- !is.na(x) & x != 0 & abs(x) < 0.5*10^-digits
  ifelse(small, formatC(x, format="e", digits=1), format_fixed(x, digits))
}


#' Format a proportion as a percentage label
#' @param x a proportion, e.g. 0.95
#' @return a string, e.g. `"95%"`
#' @noRd
format_percent <- function(x){
  # enough digits to never show a level below 100% as 100%
  paste0(format(100*x, trim=TRUE, digits=7), "%")
}


#' Name of the Baron and Kenny procedure
#' @noRd
bk_name <- "Baron and Kenny approach, as adapted for SEM by Iacobucci et al. (2007)"


#' Description of a missing test for an indeterminate classification
#' @param res an `rmedsem` object
#' @param approach `"bk"` or `"zlc"`
#' @return a string
#' @noRd
indeterminate_text <- function(res, approach){
  miss <- missing_tests(res, approach)
  sprintf("The type of mediation cannot be determined: the result of %s is not available.",
          if (length(miss) == 0) "a test" else paste(miss, collapse=" and "))
}


#' Print the Baron and Kenny Mediation Steps
#'
#' @param res an `rmedsem` object
#' @param digits an integer, number of decimal places
#' @param indent an integer, number of spaces to indent
#' @return `NULL` (invisibly)
#' @noRd
print_bk <- function(res, digits=3, indent=3){
  d <- res$med.data
  indstr <- strrep(" ", indent)
  step <- function(i, from, to, role, coef, p)
    sprintf("%sSTEP %d - '%s' -> '%s' (%s) with B=%s and %s\n", indstr, i, from, to, role,
            format_estimate(coef, digits), format_step_p(p, digits))

  cat_wrapped(sprintf("%s (significant: p < %s)", bk_name, format(sig_threshold(res))), 0)
  step1 <- step(1, res$vars$indep, res$vars$med, "X -> M", d$coefs$moi, d$pvals$moi)
  step2 <- step(2, res$vars$med, res$vars$dep, "M -> Y", d$coefs$dom, d$pvals$dom)
  step3 <- step(3, res$vars$indep, res$vars$dep, "X -> Y", d$coefs$doi, d$pvals$doi)

  type <- classification(res)$bk
  steps <- if (type == "none") c(step1, step2) else c(step1, step2, step3)
  conclusion <- switch(type,
    none = "As STEP 1 and/or STEP 2 are not significant, there is no evidence of mediation.",
    complete = paste("As STEP 1, STEP 2 and the Sobel test above are significant and STEP 3",
                     "is not, the mediation is classified as complete (a nonsignificant",
                     "direct effect does not show that it is zero)."),
    partial = paste("As STEP 1, STEP 2, STEP 3 and the Sobel test above are significant,",
                    "the mediation is classified as partial."),
    partial_sobel_ns = paste("As STEP 1, STEP 2 and STEP 3 are significant, the mediation",
                             "is classified as partial, although the Sobel test above is",
                             "not significant."),
    partial_all_ns = paste("As STEP 1 and STEP 2 are significant, the mediation is",
                           "classified as partial, although neither STEP 3 nor the Sobel",
                           "test above is significant."),
    indeterminate = indeterminate_text(res, "bk"))
  cat(steps, sep="")
  cat_wrapped(conclusion, indent + 9)
  cat("\n")
  invisible(NULL)
}


#' Print the Zhao, Lynch & Chen Mediation Steps
#'
#' @param res an `rmedsem` object
#' @param digits an integer, number of decimal places
#' @param indent an integer, number of spaces to indent
#' @return `NULL` (invisibly)
#' @noRd
print_zlc <- function(res, digits=3, indent=3){
  d <- res$med.data
  zlc.lab <- method_label(zlc_method(res))
  cat("Zhao, Lynch & Chen's approach to testing mediation\n")
  cat_wrapped(sprintf(paste("Test of the indirect effect: %s, significant if its %s CI",
                            "excludes 0; direct effect significant if p < %s"),
                      zlc.lab, format_percent(1 - sig_threshold(res)),
                      format(sig_threshold(res))), 0)

  step1 <- sprintf("%sSTEP 1 - '%s' -> '%s' (X -> Y) with B=%s and %s\n", strrep(" ", indent),
                   res$vars$indep, res$vars$dep, format_estimate(d$coefs$doi, digits),
                   format_step_p(d$pvals$doi, digits))

  conclusion <- switch(classification(res)$zlc,
    "indirect-only" = sprintf(paste("As the %s test above is significant and STEP 1 is not,",
                                    "the mediation is classified as indirect-only (full)",
                                    "mediation."), zlc.lab),
    "direct-only" = sprintf(paste("As the %s test above is not significant and STEP 1 is,",
                                  "the result is classified as direct-only nonmediation:",
                                  "there is no evidence of mediation."), zlc.lab),
    "no-effect" = sprintf(paste("As neither the %s test above nor STEP 1 is significant,",
                                "the result is classified as no-effect nonmediation: there",
                                "is no evidence of mediation or of a direct effect."), zlc.lab),
    complementary = sprintf(paste("As the %s test above and STEP 1 are significant and the",
                                  "indirect and direct effects point in the same direction,",
                                  "the mediation is classified as complementary (partial)",
                                  "mediation."), zlc.lab),
    competitive = sprintf(paste("As the %s test above and STEP 1 are significant and the",
                                "indirect and direct effects point in opposite directions,",
                                "the mediation is classified as competitive (partial)",
                                "mediation."), zlc.lab),
    indeterminate = indeterminate_text(res, "zlc"))
  cat(step1)
  cat_wrapped(conclusion, indent + 9)
  cat("\n")
  invisible(NULL)
}


#' p-value threshold of an rmedsem object
#' @param res an `rmedsem` object
#' @return the threshold used by [rmedsem()] (default 0.05)
#' @noRd
sig_threshold <- function(res){
  if (!is.null(res$med.data$sig_thresh)) res$med.data$sig_thresh
  else if (!is.null(res$p.threshold)) res$p.threshold
  else 0.05
}


#' Check whether an effect size can be interpreted
#'
#' RIT is not interpreted as the proportion mediated if the model has other
#' paths from X to Y or an interaction of X and M, if the total effect is zero, if the indirect and direct
#' effects have opposite signs (competitive mediation: RIT is then not a
#' proportion), or if the standardized total effect is small
#' (|total| < 0.2, following Kenny, https://davidakenny.net/cm/mediate.htm;
#' the standardized total effect is used also for unstandardized results, so
#' that the rule does not depend on the units of X and Y). RID is not
#' interpreted if the direct effect is zero or not significant, as the ratio
#' is then unstable.
#' @param res an `rmedsem` object
#' @param which `"RIT"` or `"RID"`
#' @return `NULL` if the effect size can be interpreted, otherwise a short
#'   description of the problem
#' @noRd
effect_size_problem <- function(res, which, digits=3){
  fmt <- function(x) format_estimate(x, digits)
  es <- res$effect.size
  if (which == "RIT" && length(res$other.routes) > 0)
    return("the model has other paths from X to Y")
  if (which == "RIT" && length(res$xm.interaction) > 0)
    return("the model has an interaction of X and M")
  if (which == "RIT") {
    r <- es$RIT
    if (is.na(r$es))
      return("the total effect is zero")
    dir <- r$tot_eff - r$ind_eff
    if (sign(r$ind_eff) * sign(dir) < 0)
      return("indirect and direct effects have opposite signs")
    # objects of earlier versions have no standardized total effect
    tot.std <- if (is.null(r$tot_eff_std)) r$tot_eff else r$tot_eff_std
    if (!is.na(tot.std) && abs(tot.std) < 0.2)
      return(sprintf("%s %s is too small (< 0.2)",
                     if (isTRUE(res$standardized)) "total effect" else "standardized total",
                     fmt(tot.std)))
  } else if (which == "RID") {
    if (is.na(es$RID$es))
      return("the direct effect is zero")
    if (is_bayes(res)) {
      # Bayesian models: the credible interval of the direct effect
      d <- res$direct.effect
      if (!isTRUE(d[["lower"]] > 0 || d[["upper"]] < 0))
        return(sprintf("the %s of the direct effect %s includes 0",
                       ci_label(res), fmt(es$RID$dir_eff)))
      return(NULL)
    }
    pval <- res$direct.effect[["pval"]]
    if (!isTRUE(pval < sig_threshold(res)))
      return(sprintf("direct effect %s is not significant, %s",
                     fmt(es$RID$dir_eff), format_step_p(pval, digits, sep=" ")))
  }
  NULL
}


#' Whether the size of the total effect could not be checked for RIT
#'
#' For unstandardized results of models without standardized estimates.
#' @param res an `rmedsem` object
#' @return logical
#' @noRd
rit_unchecked <- function(res){
  r <- res$effect.size$RIT
  # objects of earlier versions have no element tot_eff_std
  !is.null(r$tot_eff_std) && is.na(r$tot_eff_std) && is.null(effect_size_problem(res, "RIT"))
}

#' Note for `rit_unchecked()`
#' @noRd
rit_unchecked_note <- paste("The model has no standardized total effect: whether it is large",
                            "enough to interpret RIT was not checked.")


#' Print Effect Sizes from Mediation Analysis
#'
#' @param res the `rmedsem` object to print
#' @param digits an integer, number of digits to print in table
#' @param indent an integer, number of spaces to indent
#' @return `NULL` (invisibly)
#' @noRd
print_effectsize <- function(res, digits=3, indent=3){
  es <- res$effect.size
  indstr <- strrep(" ", indent)
  indesstr <- strrep(" ", indent+6)
  fmt <- function(x) format_estimate(x, digits)

  if(length(es)>0){
    cat("Effect sizes\n")
  }
  if("RIT" %in% names(es)){
    cat(sprintf("%sRIT = (Indirect effect / Total effect)\n", indstr))
    problem <- effect_size_problem(res, "RIT", digits)
    if(!is.null(problem)){
      cat_wrapped(sprintf("RIT is not reported: %s", problem), indent + 6)
    } else {
      with(es$RIT, cat(sprintf("%s(%s/%s) = %s\n", indesstr, fmt(ind_eff), fmt(tot_eff), fmt(es))))
      with(es$RIT, cat(sprintf("%sMeaning that about %.0f%% of the effect of '%s'\n", indesstr, es*100, res$vars$indep)))
      with(es$RIT, cat(sprintf("%son '%s' is mediated by '%s'\n", indesstr, res$vars$dep, res$vars$med)))
      if (rit_unchecked(res))
        cat_wrapped(rit_unchecked_note, indent + 6)
    }
  }

  if("RID" %in% names(es)){
    cat(sprintf("%sRID = (|Indirect effect| / |Direct effect|)\n", indstr))
    problem <- effect_size_problem(res, "RID", digits)
    if(!is.null(problem)){
      cat_wrapped(sprintf("RID is not reported: %s", problem), indent + 6)
    } else {
      with(es$RID, cat(sprintf("%s(%s/%s) = %s\n", indesstr, fmt(ind_eff), fmt(dir_eff), fmt(es))))
      with(es$RID, cat(sprintf("%sThat is, the mediated effect is about %3.1f times as\n", indesstr, es)))
      with(es$RID, cat(sprintf("%slarge as the direct effect of '%s' on '%s'\n", indesstr, res$vars$indep, res$vars$dep)))
    }
  }

  if("upsilon" %in% names(es)){
    cat(sprintf("%sUpsilon (v) = Variance in Y explained indirectly by X through M\n", indstr))
    cat(sprintf("%sv(unadj) = %s, v(adj) = %s\n",
                indesstr, fmt(es$upsilon$unadjusted), fmt(es$upsilon$adjusted)))
    if(!is.null(es$upsilon$posterior_mean)){
      cat(sprintf("%sPosterior mean(v) = %s, median(v) = %s\n",
                  indesstr, fmt(es$upsilon$posterior_mean), fmt(es$upsilon$posterior_median)))
      cat(sprintf("%s%s [%s, %s]\n", indesstr, ci_label(res),
                  fmt(es$upsilon$lower), fmt(es$upsilon$upper)))
    }
  }
  cat("\n")
  invisible(NULL)
}


#' Print Moderation Effects of a Moderated Mediation Model
#' @param res an `rmedsem` object with a `moderation` element
#' @param ci_moderation a logical, whether to print confidence intervals
#' @param digits an integer, number of decimal places
#' @return `NULL` (invisibly)
#' @noRd
print_moderation <- function(res, ci_moderation=FALSE, digits=3){
  moderation <- res$moderation
  moderator <- moderation$moderator

  # lhs/rhs follow the lavaan convention (lhs ~ rhs), so paths run rhs -> lhs
  direct <- Filter(\(e) !(e$coef == 0 && e$se == 0), moderation$coefs)
  indirect <- moderation$indirect.effect
  total <- moderation$total.effect
  labels <- format(c(vapply(direct, \(e) sprintf("%s -> %s", e$rhs, e$lhs), ""),
                     sprintf("%s -> %s -> %s", indirect$rhs, indirect$med, indirect$lhs),
                     sprintf("%s -> %s", total$rhs, total$lhs)))
  n.direct <- length(direct)

  fmt <- function(x) format_estimate(x, digits)
  bayes <- is_bayes(res)
  fmt_mod <- function(label, e) {
    # no p-values for posterior summaries
    test <- if (!bayes) paste0(", ", format_step_p(e$pval, digits, sep=" "))
            else if (!is.null(e$pvpos)) sprintf(", P(>0) = %s", format_fixed(e$pvpos, digits)) else ""
    out <- sprintf("   %s | %s: B = %s, %s = %s%s\n", label, moderator, fmt(e$coef),
                   if (bayes) "SD" else "se", fmt(e$se), test)
    if (ci_moderation)
      out <- paste0(out, sprintf("   %s   %s = [%s, %s]\n", strrep(" ", nchar(label)),
                                 ci_label(res), fmt(e$lower), fmt(e$upper)))
    out
  }

  cat(sprintf("\nModeration by '%s': changes of the effects from %s = 0 to 1\n",
              moderator, moderator))
  cat("\nDirect moderation effects\n")
  for (i in seq_len(n.direct))
    cat(fmt_mod(labels[i], direct[[i]]))

  cat("\nIndirect moderation effect, IE(1) - IE(0)\n")
  cat(fmt_mod(labels[n.direct + 1], indirect))
  if (!is.null(moderation$indirect.slope)) {
    cat(sprintf("   (a and b are moderated, the change depends on %s; slope at 0:)\n",
                moderator))
    cat(fmt_mod(labels[n.direct + 1], moderation$indirect.slope))
  }

  cat("\nTotal moderation effect\n")
  cat(fmt_mod(labels[n.direct + 2], total))
  cat("\n")
  invisible(NULL)
}


#' Whether an rmedsem object contains a posterior summary
#' @param res an `rmedsem` object
#' @return logical
#' @noRd
is_bayes <- function(res)
  isTRUE(res$posterior) || "bayes" %in% res$est.methods


#' Print the priors of the mediation paths
#' @param prior `NULL` or a list with elements `beta` (the default prior)
#'   and `paths` (the prior of each path)
#' @return `NULL` (invisibly)
#' @noRd
print_prior <- function(prior){
  if (is.null(prior))
    return(invisible(NULL))
  pr <- prior$paths
  if (is.null(pr) || length(unique(pr)) == 1) {
    p <- if (is.null(pr)) prior$beta else pr[[1]]
    if (!is.null(p))
      cat(sprintf("Prior of the paths: %s\n", p))
  } else {
    cat("Priors of the paths:\n")
    cat(sprintf("   %s: %s\n", names(pr), pr), sep="")
  }
  invisible(NULL)
}

#' @rdname rmedsem-methods
#' @export
print.rmedsem <- function(x, digits=3, indent=3, ci_moderation=FALSE, ...){
  check_count(digits, "digits", max=15)
  check_count(indent, "indent", min=0, max=40)
  check_flag(ci_moderation, "ci_moderation")
  print_header(x)
  if (is_bayes(x)) {
    print_prior(x$prior)
    print_bayes_table(x, digits=digits)
  } else {
    print_freq_table(x, digits=digits)
  }
  if ("bk" %in% x$med.approach)
    print_bk(x, digits=digits, indent=indent)
  if ("zlc" %in% x$med.approach)
    print_zlc(x, digits=digits, indent=indent)
  print_effectsize(x, digits=digits, indent=indent)
  if (isTRUE(x$moderation$has.moderator))
    print_moderation(x, ci_moderation=ci_moderation, digits=digits)
  invisible(x)
}
