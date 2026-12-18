#' Indent and merge strings
#' @param s a string
#' @param indent an integer how much to indent s
#' @return indented string
#' @noRd
pre_indent_merge <- function(s, indent){
  indstr <- strrep(" ", indent)
  sapply(s, \(.x) paste0(indstr,.x,collapse="")) |> paste0(collapse="")
}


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
  cat(sprintf("Significance testing of indirect effect (%s)\n",
              ifelse(res$standardized, "standardized", "unstandardized")))
  cat(sprintf("Model estimated with package '%s'\n", res$package))
  cat(with(res$vars, sprintf("Mediation effect: '%s' -> '%s' -> '%s'\n\n",
                             indep,med,dep)))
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
  fmt <- function(v) format_fixed(v, digits)
  mat <- rbind(fmt(get("coef")), fmt(get("se")), fmt(get("zval")),
               format.pval(get("pval"), digits=digits),
               sprintf("[%s, %s]", fmt(get("lower")), fmt(get("upper"))))
  dimnames(mat) <- list(c("Indirect effect", "Std. Err.", "z-value", "p-value", "CI"),
                        method_label(res$est.methods))
  print(mat, quote=FALSE, right=TRUE)
  resampling <- if (is.null(res$intervals)) intersect(res$est.methods, c("montc", "boot"))
                else names(res$intervals)[res$intervals %in% "percentile"]
  if (length(resampling) > 0)
    cat(strwrap(sprintf(paste("Note: for %s, the p-value is a normal approximation",
                              "and the CI a percentile interval."),
                        paste(method_label(resampling), collapse=" and ")), width=80),
        sep="\n")
  cat("\n")
  invisible(NULL)
}


#' Print the Table of Bayesian Indirect-Effect Tests
#' @param res an `rmedsem` object with a `bayes` element
#' @param digits an integer, number of digits to print in table
#' @return `NULL` (invisibly)
#' @noRd
print_bayes_table <- function(res, digits=3){
  b <- res$bayes
  # evidence ratios span many orders of magnitude: significant digits
  fmt_er <- function(x) ifelse(is.infinite(x), "\u221E",
                               formatC(x, format="fg", digits=digits))
  mat <- data.frame(Bayes=c(format_fixed(b[c("coef","se","pvpos","pvneg")], digits),
                            fmt_er(b[c("ERpos","ERneg")]),
                            sprintf("[%s, %s]", format_fixed(b[["lower"]], digits),
                                    format_fixed(b[["upper"]], digits))))
  rownames(mat) <- c("Indirect effect", "Posterior SD", "P(>0)", "P(<0)",
                     "ER+", "ER-", ci_type(res))
  print(mat)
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


#' Format a p-value for the BK/ZLC steps
#' @param p a p-value
#' @return e.g. `"p=0.048"` or `"p<0.001"`
#' @noRd
format_step_p <- function(p){
  if (isTRUE(p < 0.001)) "p<0.001" else sprintf("p=%5.3f", p)
}


#' Format numbers with a fixed number of decimal places
#' @param x numeric vector
#' @param digits number of decimal places
#' @return character vector; `NA` becomes `""`
#' @noRd
format_fixed <- function(x, digits){
  ifelse(is.na(x), "", formatC(x, format="f", digits=digits))
}


#' Format a proportion as a percentage label
#' @param x a proportion, e.g. 0.95
#' @return a string, e.g. `"95%"`
#' @noRd
format_percent <- function(x){
  paste0(format(100*x, trim=TRUE, digits=3), "%")
}


#' Print the Baron and Kenny Mediation Steps
#'
#' @param res an `rmedsem` object
#' @param indent an integer, number of spaces to indent
#' @return `NULL` (invisibly)
#' @noRd
print_bk <- function(res, indent=3){
  d <- res$med.data
  indstr <- strrep(" ", indent)
  indent.conclusion <- indent + 9

  cat("Baron and Kenny approach to testing mediation\n")
  step1 <- sprintf("%sSTEP 1 - '%s' -> '%s' (X -> M) with B=%5.3f and %s\n",
                   indstr, res$vars$indep, res$vars$med, d$coefs$moi, format_step_p(d$pvals$moi))
  step2 <- sprintf("%sSTEP 2 - '%s' -> '%s' (M -> Y) with B=%5.3f and %s\n",
                   indstr, res$vars$med,   res$vars$dep, d$coefs$dom, format_step_p(d$pvals$dom))
  step3 <- sprintf("%sSTEP 3 - '%s' -> '%s' (X -> Y) with B=%5.3f and %s\n",
                   indstr, res$vars$indep, res$vars$dep, d$coefs$doi, format_step_p(d$pvals$doi))

  type <- classification(res)$bk
  steps <- if (type == "none") c(step1, step2) else c(step1, step2, step3)
  conclusion <- switch(type,
    none = c(
      "As either STEP 1 or STEP 2 (or both) are not significant,\n",
      "there is no mediation.\n"),
    complete = c(
      "As STEP 1, STEP 2 and the Sobel's test above are significant\n",
      "and STEP 3 is not significant the mediation is complete.\n"),
    partial = c(
      "As STEP 1, STEP 2 and STEP 3 as well as the Sobel's test above\n",
      "are significant the mediation is partial.\n"),
    partial_sobel_ns = c(
      "As STEP 1, STEP 2 and STEP 3 are all significant and the\n",
      "Sobel's test above is not significant the mediation is partial.\n"),
    partial_all_ns = c(
      "As STEP 1 and STEP 2 are significant and neither STEP 3 nor\n",
      "the Sobel's test above is significant the mediation is partial.\n"))
  cat(steps, pre_indent_merge(conclusion, indent.conclusion), "\n", sep="")
  invisible(NULL)
}


#' Print the Zhao, Lynch & Chen Mediation Steps
#'
#' @param res an `rmedsem` object
#' @param indent an integer, number of spaces to indent
#' @return `NULL` (invisibly)
#' @noRd
print_zlc <- function(res, indent=3){
  d <- res$med.data
  indent.conclusion <- indent + 9

  zlc.lab <- method_label(zlc_method(res))
  cat("Zhao, Lynch & Chen's approach to testing mediation\n")
  cat(sprintf("Test of the indirect effect: %s, significant if its %s CI excludes 0\n",
              zlc.lab, format_percent(1 - sig_threshold(res))))

  step1 <- sprintf("  STEP 1 - '%s' -> '%s' (X -> Y) with B=%5.3f and %s\n",
                   res$vars$indep, res$vars$dep, d$coefs$doi, format_step_p(d$pvals$doi))

  conclusion <- switch(classification(res)$zlc,
    "indirect-only" = c(
      sprintf("As the %s test above is significant and STEP 1 is not\n", zlc.lab),
      "significant there is indirect-only mediation (full mediation).\n"),
    "direct-only" = c(
      sprintf("As the %s test above is not significant and STEP 1 is\n", zlc.lab),
      "significant there is direct-only nonmediation (no mediation).\n"),
    "no-effect" = c(
      sprintf("As the %s test above is not significant and STEP 1 is\n", zlc.lab),
      "not significant there is no effect nonmediation (no mediation).\n"),
    complementary = c(
      sprintf("As the %s test above is significant, STEP 1 is\n", zlc.lab),
      "significant and their coefficients point in same direction,\n",
      "there is complementary mediation (partial mediation).\n"),
    competitive = c(
      sprintf("As the %s test above is significant, STEP 1 is\n", zlc.lab),
      "significant and their coefficients point in opposite\n",
      "direction, there is competitive mediation (partial mediation).\n"))
  cat(step1, pre_indent_merge(conclusion, indent.conclusion), "\n", sep="")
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
#' paths from X to Y, if the total effect is zero, if the indirect and direct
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
effect_size_problem <- function(res, which){
  es <- res$effect.size
  if (which == "RIT" && length(res$other.routes) > 0)
    return("the model has other paths from X to Y")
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
      return(sprintf("%s %5.3f is too small (< 0.2)",
                     if (isTRUE(res$standardized)) "total effect" else "standardized total",
                     tot.std))
  } else if (which == "RID") {
    if (is.na(es$RID$es))
      return("the direct effect is zero")
    if (is_bayes(res)) {
      # Bayesian models: the credible interval of the direct effect
      d <- res$direct.effect
      if (!isTRUE(d[["lower"]] > 0 || d[["upper"]] < 0))
        return(sprintf("the %s %s of the direct effect %5.3f includes 0",
                       format_percent(res$ci.level), ci_type(res), es$RID$dir_eff))
      return(NULL)
    }
    pval <- res$direct.effect[["pval"]]
    if (!isTRUE(pval < sig_threshold(res)))
      return(sprintf("direct effect %5.3f is not significant (p = %5.3f)",
                     es$RID$dir_eff, pval))
  }
  NULL
}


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

  if(length(es)>0){
    cat("Effect sizes\n")
  }
  if("RIT" %in% names(es)){
    cat(sprintf("%sRIT = (Indirect effect / Total effect)\n", indstr))
    problem <- effect_size_problem(res, "RIT")
    if(!is.null(problem)){
      cat(sprintf("%sRIT is not reported: %s\n", indesstr, problem))
    } else {
      with(es$RIT, cat(sprintf("%s(%5.3f/%5.3f) = %5.3f\n", indesstr, ind_eff, tot_eff, es)))
      with(es$RIT, cat(sprintf("%sMeaning that about %.0f%% of the effect of '%s'\n", indesstr, es*100, res$vars$indep)))
      with(es$RIT, cat(sprintf("%son '%s' is mediated by '%s'\n", indesstr, res$vars$dep, res$vars$med)))
    }
  }

  if("RID" %in% names(es)){
    cat(sprintf("%sRID = (Indirect effect / Direct effect)\n", indstr))
    problem <- effect_size_problem(res, "RID")
    if(!is.null(problem)){
      cat(sprintf("%sRID is not reported: %s\n", indesstr, problem))
    } else {
      with(es$RID, cat(sprintf("%s(%5.3f/%5.3f) = %5.3f\n", indesstr, ind_eff, dir_eff, es)))
      with(es$RID, cat(sprintf("%sThat is, the mediated effect is about %3.1f times as\n", indesstr, es)))
      with(es$RID, cat(sprintf("%slarge as the direct effect of '%s' on '%s'\n", indesstr, res$vars$indep, res$vars$dep)))
    }
  }

  if("upsilon" %in% names(es)){
    cat(sprintf("%sUpsilon (v) = Variance in Y explained indirectly by X through M\n", indstr))
    cat(sprintf("%sv(unadj) = %5.3f, v(adj) = %5.3f\n",
                indesstr, es$upsilon$unadjusted, es$upsilon$adjusted))
    if(!is.null(es$upsilon$posterior_mean)){
      ci.level <- if (is.null(res$ci.level)) 0.95 else res$ci.level
      cat(sprintf("%sPosterior mean(v) = %5.3f, median(v) = %5.3f\n",
                  indesstr, es$upsilon$posterior_mean, es$upsilon$posterior_median))
      cat(sprintf("%s%s %s [%5.3f, %5.3f]\n", indesstr,
                  format_percent(ci.level), ci_type(res),
                  es$upsilon$lower, es$upsilon$upper))
    }
  }
  cat("\n")
  invisible(NULL)
}


#' Print Moderation Effects of a Moderated Mediation Model
#' @param res an `rmedsem` object with a `moderation` element
#' @param ci_moderation a logical, whether to print confidence intervals
#' @return `NULL` (invisibly)
#' @noRd
print_moderation <- function(res, ci_moderation=FALSE){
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

  ci.level <- if (is.null(res$ci.level)) 0.95 else res$ci.level
  fmt_mod <- function(label, e) {
    out <- sprintf("   %s | %s: B = %5.3f, se = %5.3f, p = %5.3f\n",
                   label, moderator, e$coef, e$se, e$pval)
    if (ci_moderation)
      out <- paste0(out, sprintf("   %s   %s %s = [%5.3f, %5.3f]\n",
                                 strrep(" ", nchar(label)), format_percent(ci.level),
                                 ci_type(res), e$lower, e$upper))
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
    print_bk(x, indent=indent)
  if ("zlc" %in% x$med.approach)
    print_zlc(x, indent=indent)
  print_effectsize(x, digits=digits, indent=indent)
  if (isTRUE(x$moderation$has.moderator))
    print_moderation(x, ci_moderation=ci_moderation)
  invisible(x)
}
