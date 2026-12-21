# Compares the results with those of rmedsem 1.1.1 (tests/testthat/_ref/).
# The references were made with lavaan 0.7-2, modsem 1.0.22 and plssem 0.1.4.
# Quantities that rmedsem computes deterministically from the backend's output
# must agree within `backend_tol`, which allows for numerical changes in newer
# versions of the backends (e.g. modsem's LMS optimizer, plssem's own bootstrap
# for the SEs of MC-PLS models). Quantities based on rmedsem's Monte-Carlo
# samples, and bootstrap p-values and intervals of cSEM (which were taken from
# cSEM's own tables in 1.1.1), must agree within a looser tolerance.
# P-values are compared on the scale of the normal quantile.

ref_path <- function(name) test_path("_ref", paste0(name, ".rds"))

# numbers agree to `tol` (relative); p-values are compared as normal
# quantiles, and p-values below 0.001 count as equal
expect_close <- function(new, ref, tol, label) {
  # non-numeric parts (e.g. variable names) must be identical
  other <- function(x) unlist(rapply(as.list(x), identity, classes=c("character", "logical"),
                                     how="unlist"))
  expect_identical(other(new), other(ref), label = sprintf("%s (non-numeric)", label))
  numeric_part <- function(x) unlist(rapply(as.list(x), identity, classes=c("numeric", "integer"),
                                            how="unlist"))
  new <- numeric_part(new)
  ref <- numeric_part(ref)
  if (is.null(names(ref)) && length(ref) == 1 && length(new) == 1)
    names(new) <- names(ref) <- "value"
  expect_setequal(names(new), names(ref))
  for (n in names(ref)) {
    nw <- new[[n]]
    rf <- ref[[n]]
    if (grepl("pval|pvpos|pvneg", n) && !is.na(rf)) {
      if (isTRUE(rf < 0.001 && nw < 0.001))
        next
      nw <- stats::qnorm(nw/2)
      rf <- stats::qnorm(rf/2)
    }
    expect_equal(nw, rf, tolerance = tol, label = sprintf("%s$%s", label, n))
  }
}

# results that were wrong in 1.1.1 and are tested elsewhere
changed <- list(
  # standardized LMS models: the delta and Monte-Carlo tests used the
  # correlations of the unstandardized estimates (test-modsem.R)
  modsem_simple = c("delta", "montc"),
  modsem_modmed = c("delta", "montc")
)

# tolerance for deterministic quantities, by case
# (lavaan: results differ by about 1e-8 between platforms)
backend_tol <- list(
  lavaan_std = 1e-6, lavaan_unstd = 1e-6, lavaan_latent = 1e-6,
  csem = 1e-8, blavaan_et = 1e-8, blavaan_hdi = 1e-8,
  plssem = 1e-6, plssem_mcpls = 0.05,
  modsem_simple = 0.02, modsem_medmod = 0.02, modsem_modmed = 0.02
)

# which parts of the result are simulation-based in the new or old version
stochastic <- list(
  lavaan_std = c("montc", "total.effect"),
  lavaan_unstd = c("montc", "total.effect"),
  lavaan_latent = c("montc", "total.effect"),
  csem = c("boot", "total.effect"),
  plssem = character(0),
  plssem_mcpls = c("montc", "total.effect"),
  blavaan_et = character(0),
  blavaan_hdi = character(0),
  modsem_simple = c("montc", "total.effect"),
  modsem_medmod = c("montc", "total.effect"),
  modsem_modmed = c("montc", "total.effect", "moderation")
)

for (name in names(regression_cases)) {
  test_that(sprintf("regression: %s gives the results of rmedsem 1.1.1", name), {
    skip_on_cran()
    case <- regression_cases[[name]]
    for (p in case$pkg) skip_if_not_installed(p)
    # the posterior draws of the same seed differ between versions of rstan
    # and platforms; the references were made with rstan 2.32.7 on Linux
    if (case$fit == "blavaan") {
      skip_on_ci()
      skip_if(utils::packageVersion("rstan") != "2.32.7", "rstan is not 2.32.7")
    }
    # modsem <= 1.0.24 corrected the standardized interaction effect in one
    # equation only (modsem issue 205), and the references contain this error;
    # newer versions are tested in test-modsem.R
    if (case$fit == "modsem_int")
      skip_if(utils::packageVersion("modsem") > "1.0.24", "modsem > 1.0.24")
    ref <- readRDS(ref_path(name))
    new <- unclass(regression_run(case))

    for (el in c("package", "standardized", "vars", "ci.level", "est.methods"))
      expect_identical(new[[el]], ref[[el]], label = el)
    expect_equal(new$nobs, ref$nobs)

    tol <- backend_tol[[name]]
    for (el in setdiff(ref$est.methods, c(stochastic[[name]], changed[[name]])))
      expect_close(new[[el]], ref[[el]], tol, el)
    # posterior summaries of the direct effect also store the probabilities of
    # a positive and negative effect since 1.2.0
    expect_close(new$direct.effect[names(ref$direct.effect)], ref$direct.effect, tol,
                 "direct.effect")
    # RIT was |ind| / |ind + dir| in 1.1.1; it is signed and stores the
    # standardized total effect since 1.2.0
    if (!is.null(new$effect.size$RIT))
      new$effect.size$RIT <- with(new$effect.size$RIT,
                                  list(es=abs(es), ind_eff=abs(ind_eff), tot_eff=abs(tot_eff)))
    expect_close(new$effect.size, ref$effect.size, tol, "effect.size")
    if (!is.null(ref$med.data)) {
      expect_close(new$med.data, ref$med.data, tol, "med.data")
      expect_identical(new$med.approach, ref$med.approach)
    }

    # the point estimate of the total effect is deterministic, except for
    # the Monte-Carlo mean used by lavaan and modsem in 1.1.1
    total_tol <- if ("total.effect" %in% stochastic[[name]]) max(0.05, tol) else tol
    expect_close(new$total.effect[names(ref$total.effect)], ref$total.effect, total_tol,
                 "total.effect")
    for (el in setdiff(intersect(ref$est.methods, stochastic[[name]]), changed[[name]]))
      expect_close(new[[el]], ref[[el]], max(0.05, tol), el)

    if (isTRUE(ref$moderation$has.moderator)) {
      expect_identical(new$moderation$moderator, ref$moderation$moderator)
      # paths not in the model had p-value 0 in 1.1.1, now NA
      ref_coefs <- lapply(ref$moderation$coefs, \(e) {
        if (e$coef == 0 && e$se == 0) e$pval <- NA_real_
        e
      })
      # z-values are stored since 1.2.0
      new_coefs <- Map(\(e, r) e[names(r)], new$moderation$coefs, ref_coefs)
      expect_close(new_coefs, ref_coefs, tol, "moderation$coefs")
      for (el in c("indirect.effect", "total.effect")) {
        expect_close(new$moderation[[el]]$coef, ref$moderation[[el]]$coef, tol,
                     sprintf("moderation$%s$coef", el))
        expect_close(new$moderation[[el]][c("se", "pval", "lower", "upper")],
                     ref$moderation[[el]][c("se", "pval", "lower", "upper")],
                     0.1, el)
      }
    }
  })
}
