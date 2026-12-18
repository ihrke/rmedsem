#' @rdname plot.rmedsem
#' @export
plot_effect <- function(res, description=TRUE){
  if (!inherits(res, "rmedsem"))
    stop("'res' must be an 'rmedsem' object.")
  check_flag(description, "description")
  if (length(res$other.routes) > 0)
    stop(sprintf(paste0("The effect plot is not available: the model has other paths from ",
                        "'%s' to '%s' (%s), so the total effect is not a * b + c."),
                 res$vars$indep, res$vars$dep, format_routes(res$other.routes)),
         call.=FALSE)
  if (length(res$xm.interaction) > 0)
    stop(sprintf(paste0("The effect plot is not available: the model has an interaction of ",
                        "'%s' and '%s' on '%s', so the total effect is not a * b + c."),
                 res$vars$indep, res$vars$med, res$vars$dep), call.=FALSE)
  effs <- data.frame(
    eff=factor(c("indirect", "direct", "total"), levels=c("total", "direct", "indirect")),
    value=c(res[[zlc_method(res)]][["coef"]], res$direct.effect[["coef"]],
            res$total.effect[["coef"]]))

  # wrap long texts so that they fit into small figures
  wrap <- function(txt, width) paste(strwrap(txt, width=width), collapse="\n")
  descr.label <- NULL
  if (description && !is.null(res$effect.size$RIT)) {
    problem <- effect_size_problem(res, "RIT")
    descr.label <- wrap(
      if (is.null(problem))
        paste(c(sprintf("%.1f%% of the total effect of '%s' on '%s' is mediated by '%s' (RIT).",
                        100*res$effect.size$RIT$es, res$vars$indep, res$vars$dep, res$vars$med),
                if (rit_unchecked(res)) rit_unchecked_note), collapse=" ")
      else
        sprintf("The proportion mediated (RIT) is not interpreted: %s.", problem),
      width=60)
  }

  # colour-blind safe colours (Okabe-Ito)
  ggplot2::ggplot(effs, ggplot2::aes(x=value, y=eff, fill=eff)) +
    ggplot2::geom_col(width=0.6) +
    ggplot2::geom_vline(xintercept=0) +
    ggplot2::geom_text(ggplot2::aes(label=format_estimate(value, 3),
                                    hjust=ifelse(value >= 0, -0.15, 1.15))) +
    ggplot2::scale_x_continuous(expand=ggplot2::expansion(mult=0.25)) +
    ggplot2::scale_fill_manual(values=c(indirect="#0072B2", direct="#E69F00",
                                        total="#009E73"), guide="none") +
    ggplot2::labs(title=wrap(sprintf("Effects of '%s' on '%s' via '%s'",
                                     res$vars$indep, res$vars$dep, res$vars$med),
                             width=45),
                  subtitle=sprintf("Estimation: %s (%s)%s", res$package,
                                   if (isTRUE(res$standardized)) "standardized"
                                   else "unstandardized", moderator_note(res)),
                  x="Effect", y=NULL, caption=descr.label) +
    ggplot2::theme_minimal() +
    ggplot2::theme(plot.caption=ggplot2::element_text(hjust=0))
}

#' @rdname plot.rmedsem
#' @export
plot_coef <- function(res){
  if (!inherits(res, "rmedsem"))
    stop("'res' must be an 'rmedsem' object.")
  row <- function(method, effect, v)
    data.frame(method=method, effect=effect, coef=unname(v[["coef"]]),
               lower=unname(v[["lower"]]), upper=unname(v[["upper"]]))
  d <- do.call(rbind, c(
    lapply(res$est.methods, \(m) row(m, "indirect", res[[m]])),
    list(row(NA, "direct", res$direct.effect), row(NA, "total", res$total.effect))))
  d$label <- ifelse(is.na(d$method), c(direct="Direct", total="Total")[d$effect],
                    sprintf("Indirect (%s)", method_label(d$method)))
  # one row per estimate, from top to bottom: indirect (each method), direct, total
  d$label <- factor(d$label, levels=rev(d$label))
  d$effect <- factor(d$effect, levels=c("indirect", "direct", "total"))

  ggplot2::ggplot(d, ggplot2::aes(x=coef, xmin=lower, xmax=upper, y=label, colour=effect,
                                  shape=effect)) +
    ggplot2::geom_vline(xintercept=0, linetype="dashed", colour="grey50") +
    ggplot2::geom_pointrange() +
    # colour-blind safe colours (Okabe-Ito), as in plot_effect()
    ggplot2::scale_colour_manual(values=c(indirect="#0072B2", direct="#E69F00",
                                          total="#009E73"), guide="none") +
    ggplot2::scale_shape_manual(values=c(indirect=16, direct=15, total=17), guide="none") +
    ggplot2::labs(title=paste(strwrap(sprintf("Effects of '%s' on '%s' via '%s'",
                                              res$vars$indep, res$vars$dep, res$vars$med),
                                      width=45), collapse="\n"),
                  subtitle=sprintf("%s, %s; estimated with %s%s", ci_label(res),
                                   if (isTRUE(res$standardized)) "standardized"
                                   else "unstandardized", res$package, moderator_note(res)),
                  x="Estimate", y=NULL,
                  caption=if (length(res$other.routes) > 0)
                    sprintf(paste0("Total: a * b + c for '%s' only; the model has other\n",
                                   "paths from '%s' to '%s'."),
                            res$vars$med, res$vars$indep, res$vars$dep)
                  else if (length(res$xm.interaction) > 0)
                    paste(strwrap(xm_note(res), width=60), collapse="\n")) +
    ggplot2::theme_minimal() +
    ggplot2::theme(plot.title.position="plot",
                   panel.grid.minor=ggplot2::element_blank(),
                   panel.grid.major.y=ggplot2::element_blank(),
                   axis.text=ggplot2::element_text(size=ggplot2::rel(1.1)))
}

#' Line for the subtitle of plots of moderated mediation
#' @param res an `rmedsem` object
#' @return a string, empty without moderator
#' @noRd
moderator_note <- function(res){
  if (!isTRUE(res$moderation$has.moderator))
    return("")
  sprintf("\nEffects at %s = 0 (moderator)", res$moderation$moderator)
}
