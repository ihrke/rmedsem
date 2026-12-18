#' @rdname plot.rmedsem
#' @export
plot_effect <- function(res, description=TRUE){
  if (!inherits(res, "rmedsem"))
    stop("'res' must be an 'rmedsem' object.")
  check_flag(description, "description")
  if (length(res$other.routes) > 0)
    stop(sprintf(paste0("The effect plot is not available: the model has other paths from ",
                        "'%s' to '%s' (%s), so the total effect is not a * b + c."),
                 res$vars$indep, res$vars$dep, paste(res$other.routes, collapse=", ")),
         call.=FALSE)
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
        sprintf("%.1f%% of the total effect of '%s' on '%s' is mediated by '%s' (RIT).",
                100*res$effect.size$RIT$es, res$vars$indep, res$vars$dep, res$vars$med)
      else
        sprintf("The proportion mediated (RIT) is not interpreted: %s.", problem),
      width=60)
  }

  # colour-blind safe colours (Okabe-Ito)
  ggplot2::ggplot(effs, ggplot2::aes(x=value, y=eff, fill=eff)) +
    ggplot2::geom_col(width=0.6) +
    ggplot2::geom_vline(xintercept=0) +
    ggplot2::geom_text(ggplot2::aes(label=sprintf("%.3f", value),
                                    hjust=ifelse(value >= 0, -0.15, 1.15))) +
    ggplot2::scale_x_continuous(expand=ggplot2::expansion(mult=0.25)) +
    ggplot2::scale_fill_manual(values=c(indirect="#0072B2", direct="#E69F00",
                                        total="#009E73"), guide="none") +
    ggplot2::labs(title=wrap(sprintf("Effects of '%s' on '%s' via '%s'",
                                     res$vars$indep, res$vars$dep, res$vars$med),
                             width=45),
                  subtitle=sprintf("Estimation: %s (%s)", res$package,
                                   if (isTRUE(res$standardized)) "standardized"
                                   else "unstandardized"),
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
  ymet <- as.numeric(factor(d$method))
  ymet[is.na(ymet)] <- 0
  d$var <- ifelse(is.na(d$method), d$effect,
                  sprintf("%s (%s)", d$effect, method_label(d$method)))
  d$effect <- ordered(d$effect, levels=c("total", "direct", "indirect"))
  # indirect effects of the different methods are spread around their position
  d$ypos <- as.numeric(d$effect) +
    (ymet>0)*0.25*(ymet-ceiling(length(res$est.methods)/2))

  ggplot2::ggplot(d, ggplot2::aes(x=ypos, y=coef, ymin=lower, ymax=upper, color=method))+
    ggplot2::geom_pointrange()+
    ggplot2::geom_hline(yintercept=0, linetype="dashed")+
    ggplot2::coord_flip()+
    ggplot2::theme_bw()+
    ggplot2::guides(color="none")+
    ggplot2::scale_x_continuous(breaks=d$ypos, labels=d$var)+
    ggplot2::labs(title="Coefficient plot",
                  subtitle=sprintf("Estimation: %s", res$package),
                  x="Method", y="Coefficient")+
    ggplot2::scale_fill_brewer(palette="Set1")+
    # turn off grid
    ggplot2::theme(panel.grid.major = ggplot2::element_blank(),
                   panel.grid.minor = ggplot2::element_blank(),
                   panel.background = ggplot2::element_blank(),
                   axis.text = ggplot2::element_text(size = ggplot2::rel(1.1)))

}
